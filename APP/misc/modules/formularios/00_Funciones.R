# Persistencia del catálogo PDF ----
# Rutas del catálogo y de las herramientas PDF
.for_ruta_rds <- function() file.path(.RUTAS_DOCUMENTOS$catalogos, "formularios.rds")
.for_ruta_json <- function() file.path(.RUTAS_DOCUMENTOS$catalogos, "formularios.json")
.for_ruta_historial <- function() file.path(.RUTAS_DOCUMENTOS$catalogos,
                                            "formularios_historial.rds")
.for_plantilla_inicial <- function() file.path(.ruta_app, "recursos", "formularios",
                                               "FT-GN-05_v7.pdf")
.for_python <- function() Sys.getenv("DOCUMENTOS_PYTHON", "/usr/local/bin/python3.10")
.for_script_pdf <- function() file.path(dirname(.ruta_app), "PORTAL", "app", "pdf_admin.py")

# Convierte una ruta del catálogo en ruta absoluta
.for_ruta_absoluta <- function(ruta_relativa) {
  normalizePath(file.path(.RUTAS_DOCUMENTOS$raiz, ruta_relativa), winslash = "/", mustWork = FALSE)
}

# Valida extensión, tamaño y contenido real del PDF
.for_validar_pdf <- function(archivo) {
  validacion <- racafeForms::racafeValidateInputFile(archivo, accept = ".pdf",
                                                     max_size = .FOR_MAX_PDF)
  if (!validacion$valid) stop(paste(validacion$errors, collapse = " "), call. = FALSE)
  cabecera <- readBin(archivo$datapath, what = "raw", n = 5L)
  if (!identical(rawToChar(cabecera), "%PDF-")) {
    stop("El archivo no es un PDF válido.", call. = FALSE)
  }
  invisible(archivo$datapath)
}

# Ejecuta el analizador Python y propaga sus errores
.for_ejecutar_pdf <- function(argumentos) {
  python <- .for_python()
  script <- .for_script_pdf()
  if (!file.exists(python) || !file.exists(script)) {
    stop("El analizador de formularios PDF no está disponible.", call. = FALSE)
  }
  salida <- system2(python, c(shQuote(script), argumentos), stdout = TRUE, stderr = TRUE)
  estado <- attr(salida, "status") %||% 0L
  if (!identical(as.integer(estado), 0L)) {
    stop("No fue posible analizar o convertir el PDF: ", paste(salida, collapse = " "),
         call. = FALSE)
  }
  invisible(salida)
}

# Obtiene los campos y textos de un PDF
AnalizarFormularioPDF <- function(archivo) {
  if (is.list(archivo)) {
    .for_validar_pdf(archivo)
    ruta <- archivo$datapath
  } else {
    ruta <- normalizePath(archivo, winslash = "/", mustWork = TRUE)
  }
  salida <- tempfile(pattern = "analisis-pdf-", fileext = ".json")
  on.exit(if (file.exists(salida)) unlink(salida, force = TRUE), add = TRUE)
  .for_ejecutar_pdf(c("analyze", shQuote(ruta), shQuote(salida)))
  jsonlite::fromJSON(salida, simplifyVector = FALSE)
}

# Genera la plantilla con campos nuevos y textos modificados
.for_construir_pdf <- function(origen, destino, analisis, textos) {
  configuracion <- tempfile(pattern = "config-pdf-", fileext = ".json")
  resultado <- tempfile(pattern = "resultado-pdf-", fileext = ".json")
  on.exit(unlink(c(configuracion, resultado), force = TRUE), add = TRUE)
  campos <- if (isTRUE(analisis$acroform)) list() else analisis$campos_sugeridos %||% list()
  contenido <- list(campos_nuevos = campos, textos = textos %||% list())
  writeLines(
    jsonlite::toJSON(contenido, auto_unbox = TRUE, null = "null", na = "null", pretty = TRUE),
    configuracion, useBytes = TRUE
  )
  .for_ejecutar_pdf(c(
    "build", shQuote(origen), shQuote(configuracion), shQuote(destino), shQuote(resultado)
  ))
  jsonlite::fromJSON(resultado, simplifyVector = FALSE)
}

# Publica un PDF y respalda el anterior
.for_copiar_pdf <- function(origen, destino) {
  dir.create(dirname(destino), recursive = TRUE, showWarnings = FALSE)
  temporal <- tempfile(pattern = ".plantilla-", tmpdir = dirname(destino), fileext = ".pdf")
  on.exit(if (file.exists(temporal)) unlink(temporal, force = TRUE), add = TRUE)
  if (!file.copy(origen, temporal, overwrite = TRUE)) {
    stop("No fue posible copiar el PDF.", call. = FALSE)
  }
  if (file.exists(destino)) {
    respaldo <- file.path(dirname(destino),
                          paste0("plantilla_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".pdf"))
    file.copy(destino, respaldo, overwrite = FALSE)
    unlink(destino, force = TRUE)
  }
  if (!file.rename(temporal, destino)) stop("No fue posible publicar el PDF.", call. = FALSE)
  invisible(destino)
}

# Normaliza tablas y listas del catálogo a una lista de filas
.for_filas_catalogo <- function(datos, nombre) {
  if (is.data.frame(datos) || is.matrix(datos)) {
    total <- base::nrow(datos)
    return(lapply(seq_len(total), function(i) datos[i, , drop = FALSE]))
  }
  if (!is.list(datos) || !length(datos)) return(list())
  if (all(vapply(datos, is.list, logical(1)))) return(unname(datos))
  convertido <- tryCatch(as.data.frame(datos, stringsAsFactors = FALSE, optional = TRUE),
                         error = function(e) NULL)
  if (is.null(convertido)) stop("La estructura de ", nombre, " no es válida.", call. = FALSE)
  .for_filas_catalogo(convertido, nombre)
}

# Lee un valor por cualquiera de sus dos nombres admitidos
.for_valor_catalogo <- function(fila, nombre, alterno, predeterminado = "") {
  valor <- fila[[nombre]] %||% fila[[alterno]] %||% predeterminado
  if (!length(valor)) return(predeterminado)
  valor[[1L]]
}

# Convierte un formulario al contrato JSON del portal
.for_formulario_json <- function(formulario) {
  finalidades <- formulario$finalidades %||% .FOR_FINALIDADES_FT_GN_05
  campos <- formulario$campos %||% .for_campos_desde_finalidades(finalidades)
  filas_campos <- .for_filas_catalogo(campos, "campos")
  filas_finalidades <- .for_filas_catalogo(finalidades, "finalidades")
  list(
    codigo = formulario$codigo, codigo_documento = formulario$codigo_documento,
    nombre = formulario$nombre, descripcion = formulario$descripcion, tipo = formulario$tipo,
    version = as.integer(formulario$version),
    fecha_formato = format(as.Date(formulario$fecha_formato), "%Y-%m-%d"),
    activo = isTRUE(formulario$activo), archivo = formulario$archivo,
    hash_original = formulario$hash_original %||% NA_character_,
    hash_plantilla = formulario$hash_plantilla %||% NA_character_,
    actualizado_en = format(formulario$actualizado_en, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    campos_texto = as.list(formulario$campos_texto %||% character()),
    campos = lapply(seq_along(filas_campos), function(i) {
      fila <- filas_campos[[i]]
      obligatorio <- .for_valor_catalogo(fila, "Obligatorio", "obligatorio", FALSE)
      list(
        orden = as.integer(.for_valor_catalogo(fila, "Orden", "orden", i)),
        codigo = as.character(.for_valor_catalogo(fila, "CodigoCampo", "codigo")),
        etiqueta = as.character(.for_valor_catalogo(fila, "Etiqueta", "etiqueta")),
        tipo = as.character(.for_valor_catalogo(fila, "Tipo", "tipo", "TEXTO")),
        obligatorio = isTRUE(as.logical(obligatorio)),
        valor_predeterminado = as.character(.for_valor_catalogo(
          fila, "ValorPredeterminado", "valor_predeterminado"
        )),
        valores_permitidos = as.character(.for_valor_catalogo(
          fila, "ValoresPermitidos", "valores_permitidos"
        )),
        valor_requerido = as.character(.for_valor_catalogo(fila, "ValorRequerido",
                                                           "valor_requerido")),
        campo_pdf = as.character(.for_valor_catalogo(fila, "CampoPdf", "campo_pdf")),
        campo_si = as.character(.for_valor_catalogo(fila, "CampoSi", "campo_si")),
        campo_no = as.character(.for_valor_catalogo(fila, "CampoNo", "campo_no"))
      )
    }),
    finalidades = lapply(seq_along(filas_finalidades), function(i) {
      fila <- filas_finalidades[[i]]
      list(numero = as.integer(.for_valor_catalogo(fila, "Numero", "numero", i)),
           codigo = as.character(.for_valor_catalogo(fila, "CodigoCampo", "codigo")),
           etiqueta = as.character(.for_valor_catalogo(fila, "Etiqueta", "etiqueta")),
           campo_si = as.character(.for_valor_catalogo(fila, "CampoSi", "campo_si")),
           campo_no = as.character(.for_valor_catalogo(fila, "CampoNo", "campo_no")))
    })
  )
}

# Construye los campos cuando solo existen finalidades
.for_campos_desde_finalidades <- function(finalidades) {
  dplyr::transmute(finalidades,
                   Orden = Numero, CodigoCampo, Etiqueta, Tipo = "SI_NO", Obligatorio = TRUE,
                   CampoPdf = "", CampoSi, CampoNo)
}

# Publica el catálogo que consume el portal
.for_exportar_json <- function(catalogo) {
  contenido <- jsonlite::toJSON(list(formularios = unname(lapply(catalogo, .for_formulario_json))),
                                auto_unbox = TRUE, null = "null", na = "null", pretty = TRUE)
  temporal <- tempfile(pattern = ".formularios-", tmpdir = dirname(.for_ruta_json()),
                       fileext = ".tmp")
  on.exit(if (file.exists(temporal)) unlink(temporal, force = TRUE), add = TRUE)
  writeLines(contenido, temporal, useBytes = TRUE)
  if (!file.rename(temporal, .for_ruta_json())) {
    stop("No fue posible actualizar el catálogo.", call. = FALSE)
  }
}

# Catálogo predeterminado con su plantilla
.for_catalogo_inicial <- function() {
  formulario <- .FOR_FT_GN_05_PREDETERMINADO
  destino <- .for_ruta_absoluta(formulario$archivo)
  if (!file.exists(destino) && file.exists(.for_plantilla_inicial())) {
    .for_copiar_pdf(.for_plantilla_inicial(), destino)
  }
  list(FORM_HABEAS = formulario)
}

# Crea o migra el catálogo y repone la plantilla si falta
InicializarCatalogoFormularios <- function() {
  dir.create(.RUTAS_DOCUMENTOS$catalogos, recursive = TRUE, showWarnings = FALSE)
  catalogo <- if (file.exists(.for_ruta_rds())) readRDS(.for_ruta_rds()) else list()
  migrar <- !length(catalogo) || is.null(catalogo$FORM_HABEAS$tipo) ||
    !identical(catalogo$FORM_HABEAS$tipo, "PDF_ACROFORM")
  if (migrar) {
    catalogo <- .for_catalogo_inicial()
    .EscribirRDSAtomico(catalogo, .for_ruta_rds())
  }
  formulario <- catalogo$FORM_HABEAS
  destino <- .for_ruta_absoluta(formulario$archivo)
  if (!file.exists(destino) && file.exists(.for_plantilla_inicial())) {
    .for_copiar_pdf(.for_plantilla_inicial(), destino)
  }
  .for_exportar_json(catalogo)
  if (!file.exists(.for_ruta_historial())) {
    .EscribirRDSAtomico(tibble::tibble(), .for_ruta_historial())
  }
  invisible(.for_ruta_rds())
}

# Catálogo de formularios validado
ListarCatalogoFormularios <- function() {
  InicializarCatalogoFormularios()
  catalogo <- readRDS(.for_ruta_rds())
  if (!is.list(catalogo)) stop("El catálogo de formularios no es válido.", call. = FALSE)
  catalogo
}

# Nombre en mayúscula inicial si viene todo en mayúsculas; conserva siglas como RUT
.for_nombre_visible <- function(nombre) {
  if (!grepl(" ", nombre) || nombre != toupper(nombre)) return(nombre)
  paste0(substr(nombre, 1L, 1L), tolower(substring(nombre, 2L)))
}

# Documentos base y formularios activos que se pueden solicitar
ListarRequisitosDisponibles <- function() {
  formularios <- ListarCatalogoFormularios()
  activos <- formularios[vapply(formularios, function(x) isTRUE(x$activo), logical(1))]
  catalogo <- if (length(activos)) {
    tibble::tibble(
      CodigoRequisito = unname(vapply(activos, `[[`, character(1), "codigo")),
      TipoRequisito = "FORMULARIO",
      NombreRequisito = unname(vapply(activos, function(x) .for_nombre_visible(x$nombre),
                                      character(1))),
      Obligatorio = TRUE, RequiereFirma = TRUE
    )
  } else .REQUISITOS_BASE[0, , drop = FALSE]
  dplyr::bind_rows(dplyr::filter(.REQUISITOS_BASE, TipoRequisito != "FORMULARIO"), catalogo)
}

# Formulario del catálogo por código
ObtenerFormularioCatalogo <- function(codigo) {
  codigo <- .ValidarCodigoRuta(codigo, "código de formulario")
  formulario <- ListarCatalogoFormularios()[[codigo]]
  if (is.null(formulario)) stop("El formulario no existe.", call. = FALSE)
  formulario
}

# Interpreta los valores afirmativos admitidos en Excel
.for_logico_mapeo <- function(x) {
  toupper(trimws(as.character(x))) %in% c("TRUE", "VERDADERO", "SI", "SÍ", "1", "X")
}

# Unifica nombres y tipos del mapeo y valida sus reglas
.for_normalizar_mapeo_formulario <- function(datos) {
  alias <- c(orden = "Orden", numero = "Orden", codigo = "CodigoCampo", codigocampo = "CodigoCampo",
             codigo_campo = "CodigoCampo", etiqueta = "Etiqueta", tipo = "Tipo",
             obligatorio = "Obligatorio", valorpredeterminado = "ValorPredeterminado",
             valor_predeterminado = "ValorPredeterminado", valorespermitidos = "ValoresPermitidos",
             valores_permitidos = "ValoresPermitidos", valorrequerido = "ValorRequerido",
             valor_requerido = "ValorRequerido", campopdf = "CampoPdf", campo_pdf = "CampoPdf",
             camposi = "CampoSi", campo_si = "CampoSi", campono = "CampoNo", campo_no = "CampoNo")
  es_columnar <- any(tolower(names(datos)) %in% names(alias))
  if (is.list(datos) && !is.data.frame(datos) && length(datos) &&
      all(vapply(datos, is.list, logical(1))) && !es_columnar) {
    datos <- dplyr::bind_rows(datos)
  } else {
    if (is.list(datos) && !is.data.frame(datos) && es_columnar) {
      datos <- lapply(datos, unlist, recursive = TRUE, use.names = FALSE)
    }
    datos <- tibble::as_tibble(datos)
  }
  for (origen in names(datos)) {
    clave <- tolower(origen)
    if (!clave %in% names(alias)) next
    destino <- unname(alias[[clave]])
    if (!destino %in% names(datos)) names(datos)[names(datos) == origen] <- destino
  }
  esenciales <- c("Orden", "CodigoCampo", "Etiqueta", "Tipo", "Obligatorio")
  faltantes <- setdiff(esenciales, names(datos))
  if (length(faltantes)) stop("Faltan columnas: ", paste(faltantes, collapse = ", "), call. = FALSE)
  predeterminados <- list(ValorPredeterminado = "", ValoresPermitidos = "", ValorRequerido = "",
                          CampoPdf = "", CampoSi = "", CampoNo = "")
  for (columna in names(predeterminados)) {
    if (!columna %in% names(datos)) datos[[columna]] <- predeterminados[[columna]]
  }
  datos <- datos[, .FOR_COLUMNAS_MAPEO, drop = FALSE]
  datos$Orden <- suppressWarnings(as.integer(datos$Orden))
  datos$CodigoCampo <- toupper(trimws(as.character(datos$CodigoCampo)))
  datos$Etiqueta <- trimws(as.character(datos$Etiqueta))
  datos$Tipo <- toupper(trimws(as.character(datos$Tipo)))
  datos$Obligatorio <- .for_logico_mapeo(datos$Obligatorio)
  texto <- c("ValorPredeterminado", "ValoresPermitidos", "ValorRequerido",
             "CampoPdf", "CampoSi", "CampoNo")
  datos[texto] <- lapply(datos[texto], function(x) trimws(as.character(x)))
  simples <- datos$Tipo %in% c("TEXTO", "CASILLA")
  si_no <- datos$Tipo == "SI_NO"
  if (any(is.na(datos$Orden)) || any(datos$Orden < 1L) || anyDuplicated(datos$Orden) ||
      anyDuplicated(datos$CodigoCampo) || any(!grepl("^[A-Z][A-Z0-9_]*$", datos$CodigoCampo)) ||
      any(!nzchar(datos$Etiqueta)) || any(!datos$Tipo %in% c("TEXTO", "CASILLA", "SI_NO")) ||
      any(simples & !nzchar(datos$CampoPdf)) ||
      any(si_no & (!nzchar(datos$CampoSi) | !nzchar(datos$CampoNo)))) {
    stop("El mapeo de campos no es válido.", call. = FALSE)
  }
  validos <- mapply(function(valor, requerido, catalogo) {
    opciones <- trimws(strsplit(catalogo, "|", fixed = TRUE)[[1L]])
    opciones <- opciones[nzchar(opciones)]
    objetivos <- c(valor, requerido)
    objetivos <- objetivos[nzchar(objetivos)]
    !length(opciones) || all(objetivos %in% opciones)
  }, datos$ValorPredeterminado, datos$ValorRequerido, datos$ValoresPermitidos)
  if (any(!validos)) {
    stop("El valor predeterminado o requerido no pertenece a los valores permitidos.",
         call. = FALSE)
  }
  dplyr::arrange(datos, Orden)
}

# Lee el mapeo de campos desde Excel
LeerMapeoFormularioExcel <- function(archivo) {
  if (is.null(archivo)) return(NULL)
  validacion <- racafeForms::racafeValidateInputFile(archivo, accept = ".xlsx",
                                                     max_size = 5 * 1024^2)
  if (!validacion$valid) stop(paste(validacion$errors, collapse = " "), call. = FALSE)
  datos <- openxlsx::read.xlsx(archivo$datapath, sheet = 1, check.names = FALSE)
  .for_normalizar_mapeo_formulario(datos)
}

# Guarda una versión del formulario y conserva la anterior en el historial
GuardarFormularioCatalogo <- function(formulario, archivo_pdf, usuario, analisis = NULL,
                                      textos = list()) {
  codigo <- toupper(trimws(as.character(formulario$codigo)[1L]))
  if (!grepl("^FORM_[A-Z0-9_]+$", codigo)) {
    stop("El código del formulario no es válido.", call. = FALSE)
  }
  version <- suppressWarnings(as.integer(formulario$version))
  if (is.na(version) || version < 1L) stop("La versión debe ser un entero positivo.", call. = FALSE)
  catalogo <- ListarCatalogoFormularios()
  anterior <- catalogo[[codigo]]
  if (is.null(archivo_pdf) && is.null(anterior)) {
    stop("Cargue el PDF del formulario.", call. = FALSE)
  }
  carpeta_relativa <- file.path("catalogos", "formularios", codigo, sprintf("v%03d", version))
  ruta_relativa <- file.path(carpeta_relativa, "plantilla.pdf")
  original_relativa <- file.path(carpeta_relativa, "original.pdf")
  destino <- .for_ruta_absoluta(ruta_relativa)
  original <- .for_ruta_absoluta(original_relativa)
  if (!is.null(archivo_pdf)) {
    .for_validar_pdf(archivo_pdf)
    .for_copiar_pdf(archivo_pdf$datapath, original)
    analisis <- analisis %||% AnalizarFormularioPDF(original)
    dir.create(dirname(destino), recursive = TRUE, showWarnings = FALSE)
    resultado_pdf <- .for_construir_pdf(original, destino, analisis, textos)
  } else if (!file.exists(destino) && !is.null(anterior) &&
             file.exists(.for_ruta_absoluta(anterior$archivo))) {
    .for_copiar_pdf(.for_ruta_absoluta(anterior$archivo), destino)
    resultado_pdf <- list(sha256 = digest::digest(file = destino, algo = "sha256"))
  } else {
    resultado_pdf <- list(sha256 = digest::digest(file = destino, algo = "sha256"))
  }
  if (!file.exists(original)) {
    origen_anterior <- anterior$archivo_original %||% anterior$archivo %||% ruta_relativa
    .for_copiar_pdf(.for_ruta_absoluta(origen_anterior), original)
  }
  analisis <- analisis %||% AnalizarFormularioPDF(destino)
  finalidades <- formulario$finalidades %||% anterior$finalidades %||% .FOR_FINALIDADES_FT_GN_05
  campos <- formulario$campos %||% anterior$campos %||% .for_campos_desde_finalidades(finalidades)
  campos <- .for_normalizar_mapeo_formulario(campos)
  nuevo <- list(
    codigo = codigo, codigo_documento = trimws(formulario$codigo_documento),
    nombre = trimws(formulario$nombre),
    descripcion = "Seleccione SI o NO para cada finalidad indicada en el formato oficial.",
    tipo = "PDF_ACROFORM", version = version, fecha_formato = as.Date(formulario$fecha_formato),
    activo = isTRUE(formulario$activo), archivo = ruta_relativa,
    archivo_original = original_relativa,
    hash_original = digest::digest(file = original, algo = "sha256"),
    hash_plantilla = resultado_pdf$sha256 %||% digest::digest(file = destino, algo = "sha256"),
    analisis = analisis, modificaciones_texto = textos,
    actualizado_en = as.POSIXct(Sys.time(), tz = "UTC"), actualizado_por = trimws(usuario),
    campos_texto = c(nombre = "Texto1", identificacion = "Texto2", fecha = "Texto3"),
    campos = campos, finalidades = finalidades
  )
  if (!nzchar(nuevo$codigo_documento) || !nzchar(nuevo$nombre) || is.na(nuevo$fecha_formato)) {
    stop("Código documental, nombre y fecha del formato son obligatorios.", call. = FALSE)
  }
  .ConBloqueo("formularios", {
    if (!is.null(anterior)) {
      historial <- readRDS(.for_ruta_historial())
      fila <- tibble::tibble(
        Codigo = anterior$codigo, CodigoDocumento = anterior$codigo_documento,
        Version = anterior$version, FechaFormato = as.Date(anterior$fecha_formato),
        ActualizadoEn = anterior$actualizado_en, ActualizadoPor = anterior$actualizado_por,
        Archivo = anterior$archivo
      )
      .EscribirRDSAtomico(dplyr::bind_rows(historial, fila), .for_ruta_historial())
    }
    catalogo[[codigo]] <- nuevo
    .EscribirRDSAtomico(catalogo, .for_ruta_rds())
    .for_exportar_json(catalogo)
  })
  nuevo
}
