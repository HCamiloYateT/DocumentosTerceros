# Lectura documental y persistencia del expediente ----
# Argumentos y dependencias del proceso
args <- commandArgs(trailingOnly = TRUE)
if (!length(args) %in% 3:4) {
  stop("Uso: document_reader.R SOLICITUD REQUISITO PDF [VALIDAR]", call. = FALSE)
}

required <- c("dplyr", "digest", "jsonlite", "openxlsx", "pdftools", "stringr", "tibble")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) {
  stop("Instale las dependencias R: ", paste(missing, collapse = ", "), call. = FALSE)
}

# Reutiliza la persistencia de la aplicación Shiny
script_arg <- grep("^--file=", commandArgs(), value = TRUE)
script_path <- normalizePath(sub("^--file=", "", script_arg[[1L]]), winslash = "/", mustWork = TRUE)
.ruta_app <- normalizePath(file.path(dirname(script_path), "..", "..", "APP"), winslash = "/",
                           mustWork = TRUE)

source(file.path(.ruta_app, "misc", "config", "00_config.R"), local = FALSE)
source(file.path(.ruta_app, "misc", "datos", "00_contratos.R"), local = FALSE)
source(file.path(.ruta_app, "misc", "datos", "01_persistencia.R"), local = FALSE)
source(file.path(.ruta_app, "misc", "datos", "02_comunicaciones.R"), local = FALSE)

# Datos de la carga
codigo_solicitud <- trimws(toupper(args[[1L]]))
codigo_requisito <- trimws(toupper(args[[2L]]))
pdf_path <- normalizePath(args[[3L]], winslash = "/", mustWork = TRUE)

# Columnas del resumen de administradores
.columnas_admin <- function() {
  c("tipo_id_codigo", "num_id", "tipo_admin_codigo", "tipo_admin_desc", "primer_apellido",
    "segundo_apellido", "primer_nombre", "segundo_nombre", "razon_social", "porcentaje",
    "id_administrador")
}

# Fila de un administrador con la estructura común de RUT y CERL
.admin_row <- function(tipo_id, numero, codigo, descripcion, pa = "", sa = "", pn = "", sn = "",
                       razon_social = NA_character_) {
  data.frame(tipo_id_codigo = tipo_id, num_id = numero, tipo_admin_codigo = as.integer(codigo),
             tipo_admin_desc = descripcion, primer_apellido = pa, segundo_apellido = sa,
             primer_nombre = pn, segundo_nombre = sn, razon_social = razon_social,
             porcentaje = NA_real_, id_administrador = NA_character_, stringsAsFactors = FALSE)
}

# RUT DIAN: conserva la estrategia anterior basada en pdftotext -layout ----
# Mayúsculas sin tildes para comparar etiquetas
.rut_norm <- function(x) toupper(iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT"))

# Separa apellidos y nombres por columnas
.rut_nombres <- function(linea) {
  tokens <- stringr::str_split(stringr::str_trim(toupper(linea)), "\\s{2,}")[[1L]]
  tokens <- stringr::str_trim(tokens[nzchar(stringr::str_trim(tokens))])
  valor <- function(i) if (i <= length(tokens)) tokens[[i]] else ""
  list(pa = valor(1L), sa = valor(2L), pn = valor(3L), sn = valor(4L))
}

# Número de documento sin el código de tipo
.rut_numero <- function(linea, codigo) {
  matches <- stringr::str_extract_all(linea, "(?:\\d\\s+){3,}\\d|\\d{6,}")[[1L]]
  if (!length(matches)) return(NA_character_)
  numeros <- stringr::str_replace_all(matches, "\\s+", "")
  numero <- numeros[[which.max(nchar(numeros))]]
  if (!is.na(codigo) && startsWith(numero, codigo)) numero <- substring(numero, nchar(codigo) + 1L)
  if (nchar(numero) < 4L) NA_character_ else numero
}

# Representantes legales de la sección 98 del RUT
.leer_rut <- function(path) {
  paginas <- pdftools::pdf_text(path)
  if (!length(paginas) || all(!nzchar(trimws(paginas)))) stop("El RUT no contiene texto extraíble.")
  temporal <- tempfile(fileext = ".txt")
  on.exit(unlink(temporal), add = TRUE)
  estado <- suppressWarnings(system2("pdftotext", c("-layout", "-enc", "UTF-8", path, temporal),
                                     stdout = FALSE, stderr = FALSE))
  texto <- if (identical(estado, 0L) && file.exists(temporal)) {
    paste(readLines(temporal, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  } else paste(paginas, collapse = "\n")
  lineas <- stringr::str_split(texto, "\n")[[1L]]
  tipos <- c("REPRS LEGAL PRIN" = 1L, "REPRS LEGAL SUPL" = 2L,
             "REP LEGAL PRINC" = 1L, "REP LEGAL SUPLEN" = 2L)
  documentos <- c("CEDULA DE CIUDADANI" = "13", "CEDULA DE CIUDADAN" = "13",
                  "PASAPORTE" = "21", "NIT" = "31", "CEDULA DE EXTRANJERI" = "22")
  filas <- list()
  for (i in which(stringr::str_detect(.rut_norm(lineas), "98\\.\\s*REPRESENTACI"))) {
    valor_98 <- if (i < length(lineas)) .rut_norm(lineas[[i + 1L]]) else ""
    tipo <- names(tipos)[vapply(names(tipos),
                                function(x) stringr::str_detect(valor_98, stringr::fixed(x)),
                                logical(1))]
    if (!length(tipo)) next
    tipo <- tipo[[1L]]
    doc <- numero <- NA_character_
    nombres <- list(pa = "", sa = "", pn = "", sn = "")
    limite <- min(i + 16L, length(lineas))
    for (j in seq.int(i + 2L, limite)) {
      etiqueta <- .rut_norm(lineas[[j]])
      if (stringr::str_detect(etiqueta, "100\\.\\s*TIPO\\s*DE\\s*DOCUMENTO") &&
          j < length(lineas)) {
        valor <- .rut_norm(lineas[[j + 1L]])
        hallado <- names(documentos)[vapply(names(documentos), function(x) {
          stringr::str_detect(valor, stringr::fixed(x))
        }, logical(1))]
        if (length(hallado)) {
          doc <- documentos[[hallado[[1L]]]]
          numero <- .rut_numero(valor, doc)
        }
      }
      if (stringr::str_detect(etiqueta, "104\\.\\s*PRIMER\\s*APELLIDO") && j < length(lineas)) {
        nombres <- .rut_nombres(lineas[[j + 1L]])
      }
    }
    if (!nzchar(nombres$pa) && !nzchar(nombres$pn)) next
    codigo <- tipos[[tipo]]
    filas[[length(filas) + 1L]] <- .admin_row(
      doc, numero, codigo, if (codigo == 1L) "Representante Legal Principal" else
        "Representante Legal Suplente", nombres$pa, nombres$sa, nombres$pn, nombres$sn
    )
  }
  if (!length(filas)) {
    # Solo una persona natural (casilla 24) puede no tener representantes: resumen sin filas
    casilla <- which(stringr::str_detect(.rut_norm(lineas), "24\\.\\s*TIPO\\s*DE\\s*CONTRIBUYENTE"))
    valor_24 <- .rut_norm(lineas[c(casilla, casilla + 1L, casilla + 2L)])
    if (any(stringr::str_detect(valor_24, "PERSONA\\s+NATURAL"), na.rm = TRUE)) {
      return(.admin_row("", "", 1L, "")[0L, ])
    }
    stop("No se encontraron representantes legales en el RUT.")
  }
  dplyr::arrange(dplyr::bind_rows(filas), tipo_admin_codigo)
}

# CERL: extracción regex del bloque NOMBRAMIENTOS ----
# Mayúsculas sin tildes ni espacios repetidos
.cerl_norm <- function(x) {
  x <- iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT")
  stringr::str_trim(stringr::str_replace_all(toupper(x), "\\s+", " "))
}

# Código y descripción de cada cargo reconocido
.cerl_cargo <- c(
  "REPRESENTANTE LEGAL SUPLENTE" = "2|Representante Legal Suplente",
  "REPRESENTANTE LEGAL" = "1|Representante Legal", "GERENTE SUPLENTE" = "4|Gerente Suplente",
  "SUPLENTE DEL GERENTE" = "4|Gerente Suplente", "GERENTE" = "3|Gerente",
  "REVISOR FISCAL SUPLENTE" = "10|Revisor Fiscal Suplente",
  "REVISOR FISCAL PRINCIPAL" = "9|Revisor Fiscal", "REVISOR FISCAL" = "9|Revisor Fiscal",
  "FIRMA REVISORA" = "9|Revisor Fiscal", "CONTADOR" = "12|Contador",
  "PRESIDENTE CONSEJO DE ADMINISTRACION" = "5|Miembro Consejo de Administracion",
  "MIEMBRO CONSEJO DE ADMINISTRACION" = "5|Miembro Consejo de Administracion",
  "MIEMBRO CONSEJO DIRECTIVO" = "6|Miembro Consejo Directivo",
  "MIEMBRO COMITE DE ADMINISTRACION" = "7|Miembro Comite de Administracion",
  "MIEMBRO PRINCIPAL JUNTA DIRECTIVA" = "8|Miembro Junta Directiva",
  "MIEMBRO SUPLENTE JUNTA DIRECTIVA" = "8|Miembro Junta Directiva",
  "MIEMBRO JUNTA DIRECTIVA" = "8|Miembro Junta Directiva",
  "SOCIO ACCIONISTA" = "11|Socio Accionista", "BENEFICIARIO FINAL" = "13|Beneficiario Final"
)

# Nombre y documento contenidos en una línea
.cerl_persona <- function(linea) {
  patron <- paste0("^([A-Z][A-Z ]+?)\\s+(C\\.C\\.|C\\.E\\.|NIT|PPT|PEP|RC\\b|TI\\b|CD\\b|PA\\b)",
                   "\\.?\\s*(?:N[Oo]\\.?\\s*)?(\\d[\\d.]*)")
  match <- stringr::str_match(linea, patron)
  if (is.na(match[1L, 1L])) return(NULL)
  list(nombre = stringr::str_trim(match[1L, 2L]), tipo = gsub("\\.", "", match[1L, 3L]),
       numero = sub("^0+", "", gsub("\\D", "", match[1L, 4L])))
}

# Separa nombres según el orden que usa la cámara de comercio
.cerl_nombres <- function(nombre, orden = "AP_NOM") {
  partes <- stringr::str_split(stringr::str_trim(nombre), "\\s+")[[1L]]
  n <- length(partes)
  if (n == 1L) return(list(pa = partes[[1L]], sa = "", pn = "", sn = ""))
  if (orden == "NOM_AP") {
    return(list(pa = partes[[max(2L, n - 1L)]], sa = if (n > 2L) partes[[n]] else "",
                pn = partes[[1L]],
                sn = if (n > 3L) paste(partes[2L:(n - 2L)], collapse = " ") else ""))
  }
  list(pa = partes[[1L]], sa = if (n > 2L) partes[[2L]] else "",
       pn = partes[[if (n > 2L) 3L else 2L]],
       sn = if (n > 3L) paste(partes[4L:n], collapse = " ") else "")
}

# Administradores de la sección de nombramientos
.leer_cerl <- function(path) {
  texto <- paste(pdftools::pdf_text(path), collapse = "\n")
  if (!nzchar(trimws(texto))) stop("El CERL no contiene texto extraíble.")
  texto_norm <- iconv(toupper(texto), from = "UTF-8", to = "ASCII//TRANSLIT")
  inicio <- stringr::str_locate(texto_norm, "(?m)^\\s*NOMBRAMIENTOS\\s*$")[1L, "start"]
  if (is.na(inicio)) inicio <- stringr::str_locate(texto_norm, "NOMBRAMIENTOS")[1L, "start"]
  if (is.na(inicio)) stop("El CERL no contiene la sección NOMBRAMIENTOS.")
  bloque <- substring(texto, inicio)
  fin <- stringr::str_locate(toupper(bloque), "RECURSOS CONTRA LOS ACTOS")[1L, "start"]
  if (!is.na(fin)) bloque <- substring(bloque, 1L, fin - 1L)
  lineas <- .cerl_norm(stringr::str_split(bloque, "\n")[[1L]])
  nombre_primero <- stringr::str_detect(texto_norm, "CAMARA DE COMERCIO DEL HUILA|CASANARE")
  camara <- if (nombre_primero) "NOM_AP" else "AP_NOM"
  cargo_actual <- NULL
  cargo_seccion <- NULL
  filas <- list()
  cargos <- names(.cerl_cargo)[order(-nchar(names(.cerl_cargo)))]
  for (linea in lineas[nzchar(lineas)]) {
    if (stringr::str_detect(linea, "JUNTA DIRECTIVA")) {
      cargo_seccion <- "8|Miembro Junta Directiva"
    } else if (stringr::str_detect(linea, "CONSEJO DE ADMINISTRACION")) {
      cargo_seccion <- "5|Miembro Consejo de Administracion"
    } else if (stringr::str_detect(linea, "CONSEJO DIRECTIVO")) {
      cargo_seccion <- "6|Miembro Consejo Directivo"
    } else if (stringr::str_detect(linea, "COMITE DE ADMINISTRACION")) {
      cargo_seccion <- "7|Miembro Comite de Administracion"
    }
    if (stringr::str_detect(linea, paste0(
      "^(PRIMER|SEGUNDO|TERCER|CUARTO|QUINTO|SEXTO|SEPTIMO|OCTAVO|NOVENO|DECIMO)\\s+RENGLON$"
    ))) {
      cargo_actual <- cargo_seccion
      next
    }
    cargo_linea <- cargos[vapply(cargos, function(x) startsWith(linea, x), logical(1))]
    persona <- NULL
    if (length(cargo_linea)) {
      cargo_nombre <- cargo_linea[[1L]]
      cargo_actual <- .cerl_cargo[[cargo_nombre]]
      resto <- stringr::str_trim(sub(paste0("^", cargo_nombre), "", linea))
      if (nzchar(resto)) persona <- .cerl_persona(resto)
    } else {
      persona <- .cerl_persona(linea)
    }
    if (is.null(persona) || is.null(cargo_actual)) next
    partes_cargo <- strsplit(cargo_actual, "|", fixed = TRUE)[[1L]]
    tipo_doc <- c(CC = "C", CE = "E", NIT = "N", PA = "P", PPT = "H", PEP = "J",
                  RC = "R", TI = "T", CD = "D")[[persona$tipo]]
    if (identical(persona$tipo, "NIT")) {
      fila <- .admin_row(tipo_doc, persona$numero, partes_cargo[[1L]], partes_cargo[[2L]],
                         razon_social = persona$nombre)
    } else {
      nombres <- .cerl_nombres(persona$nombre, camara)
      fila <- .admin_row(tipo_doc, persona$numero, partes_cargo[[1L]], partes_cargo[[2L]],
                         nombres$pa, nombres$sa, nombres$pn, nombres$sn)
    }
    filas[[length(filas) + 1L]] <- fila
  }
  if (!length(filas)) stop("No se encontraron administradores en el CERL.")
  dplyr::distinct(dplyr::bind_rows(filas), tipo_admin_codigo, num_id, .keep_all = TRUE)
}

# Identidad y vigencia ----
# Etiquetas propias de cada documento y de su fecha de expedición, sin tildes
.documentos <- list(
  DOC_RUT = list(nombre = "RUT de la DIAN",
                 identidad = "24\\. ?TIPO DE CONTRIBUYENTE|98\\. ?REPRESENTACION",
                 fecha = "FECHA (?:DE )?GENERACION (?:DEL )?DOCUMENTO PDF"),
  DOC_CERL = list(nombre = "certificado de existencia y representación legal",
                  identidad = "CERTIFICADO DE EXISTENCIA Y REPRESENTACION LEGAL",
                  fecha = "FECHA (?:DE )?EXPEDICION")
)
.meses <- c("ENERO", "FEBRERO", "MARZO", "ABRIL", "MAYO", "JUNIO", "JULIO", "AGOSTO",
            "SEPTIEMBRE", "OCTUBRE", "NOVIEMBRE", "DICIEMBRE")

# Fecha que sigue a la etiqueta: 2026-01-31, 31/01/2026 o 31 de enero de 2026
.fecha_expedicion <- function(texto, etiqueta) {
  formatos <- paste0("(\\d{4}[-/]\\d{1,2}[-/]\\d{1,2}|\\d{1,2}[-/]\\d{1,2}[-/]\\d{4}|",
                     "\\d{1,2} DE [A-Z]+ DEL? \\d{4})")
  valor <- stringr::str_match(texto, paste0(etiqueta, " ?:? ?", formatos))[1L, 2L]
  partes <- stringr::str_split(valor, "[-/]| DEL? ")[[1L]]
  if (length(partes) != 3L) return(as.Date(NA))
  if (partes[[2L]] %in% .meses) partes[[2L]] <- match(partes[[2L]], .meses)
  if (nchar(partes[[1L]]) == 4L) partes <- rev(partes)
  as.Date(paste(partes, collapse = "-"), format = "%d-%m-%Y")
}

# Detiene la lectura si no es el documento pedido o superó los días exigidos
.validar_documento <- function(path, codigo, vigencia) {
  documento <- .documentos[[codigo]]
  if (is.null(documento)) stop("El requisito no tiene lector configurado.")
  texto <- .cerl_norm(paste(pdftools::pdf_text(path), collapse = " "))
  if (!nzchar(texto)) stop("El documento no contiene texto extraíble.")
  if (!stringr::str_detect(texto, documento$identidad)) {
    stop("El archivo no corresponde a un ", documento$nombre, ".")
  }
  if (is.na(vigencia) || vigencia == 0L) return(invisible(TRUE))
  fecha <- .fecha_expedicion(texto, documento$fecha)
  if (is.na(fecha)) stop("No se encontró la fecha de expedición del documento.")
  dias <- as.integer(as.Date(Sys.time(), tz = "America/Bogota") - fecha)
  if (dias < 0L) stop("La fecha de expedición del documento es posterior a hoy.")
  if (dias > vigencia) {
    stop("El documento se expidió el ", format(fecha, "%d/%m/%Y"), " (hace ", dias,
         " días). Se aceptan máximo ", vigencia, ".")
  }
  invisible(TRUE)
}

# Ejecución ----
# Comprueba el documento, extrae los datos e informa al portal los errores de lectura
resultado <- tryCatch({
  requisitos <- ListarRequisitosSolicitudes(codigo_solicitud)
  vigencia <- requisitos$VigenciaDias[match(codigo_requisito, requisitos$CodigoRequisito)]
  .validar_documento(pdf_path, codigo_requisito, vigencia)
  if (identical(codigo_requisito, "DOC_RUT")) .leer_rut(pdf_path) else .leer_cerl(pdf_path)
}, error = function(e) {
    cat("ERROR\nEXTRACTION_FAILED\n", conditionMessage(e), "\n", sep = "")
    quit(save = "no", status = 2L, runLast = FALSE)
  })

# La validación previa informa el resultado sin guardar el documento
if (identical(args[4L], "VALIDAR")) {
  cat("JSON\n", jsonlite::toJSON(list(message = "Documento validado correctamente.",
                                      administradores = nrow(resultado)), auto_unbox = TRUE), "\n",
      sep = "")
  quit(save = "no", runLast = FALSE)
}

# Guarda el documento y los metadatos de la extracción
ruta_version <- GuardarDocumentoSolicitud(
  codigo_solicitud, codigo_requisito, pdf_path, resultado, "TERCERO"
)
metadata_path <- file.path(ruta_version, "extraccion.json")
metadata_tmp <- tempfile(pattern = ".extraccion-", tmpdir = ruta_version, fileext = ".tmp")
writeLines(
  jsonlite::toJSON(
    list(administradores = nrow(resultado),
         extraido_en = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")),
    auto_unbox = TRUE
  ),
  metadata_tmp,
  useBytes = TRUE
)
if (!file.rename(metadata_tmp, metadata_path)) {
  stop("No fue posible guardar el resultado de extracción.")
}
cat("JSON\n", jsonlite::toJSON(list(message = "Documento leído y almacenado correctamente.",
                                    administradores = nrow(resultado)), auto_unbox = TRUE), "\n",
    sep = "")
