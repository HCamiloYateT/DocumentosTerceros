# Funciones del módulo Solicitudes ----
# Imagen del código QR incrustable en la interfaz
.sol_qr_data_uri <- function(enlace) {
  archivo <- tempfile(fileext = ".png")
  on.exit({
    if (grDevices::dev.cur() > 1L) grDevices::dev.off()
    unlink(archivo, force = TRUE)
  }, add = FALSE)
  grDevices::png(archivo, width = 700, height = 700, bg = "white")
  graphics::plot(qrcode::qr_code(enlace))
  grDevices::dev.off()
  base64enc::dataURI(file = archivo, mime = "image/png")
}

# Primer valor como texto limpio, vacío si falta
.sol_texto <- function(x) {
  if (is.null(x) || !length(x) || is.na(x[1L])) return("")
  # Excel entrega números: 900000000 no debe convertirse en 9e+08
  if (is.numeric(x)) return(format(x[1L], scientific = FALSE, digits = 15, trim = TRUE))
  trimws(as.character(x[1L]))
}

# Entero de un valor capturado, faltante si no es un número
.sol_entero <- function(x) suppressWarnings(as.integer(x %||% NA))

# Dígito de verificación de un NIT según la DIAN
.sol_dv <- function(nit) {
  cifras <- rev(as.integer(strsplit(nit, "")[[1L]]))
  pesos <- c(3L, 7L, 13L, 17L, 19L, 23L, 29L, 37L, 41L, 43L)[seq_along(cifras)]
  residuo <- sum(cifras * pesos) %% 11L
  as.character(if (residuo > 1L) 11L - residuo else residuo)
}

# Separa el número, sin puntos ni espacios, del dígito de verificación escrito tras un guion
.sol_documento <- function(tipo, valor) {
  numero <- toupper(gsub("[[:space:].,]", "", .sol_texto(valor)))
  con_dv <- identical(tipo, "NIT") && grepl("^[0-9]+-[0-9]$", numero)
  list(numero = if (con_dv) sub("-.$", "", numero) else numero,
       dv = if (con_dv) sub("^.*-", "", numero) else "")
}

# Celular sin separadores ni el indicativo de Colombia
.sol_celular <- function(valor) {
  sub("^\\+?57(3[0-9]{9})$", "\\1", gsub("[[:space:]().-]", "", .sol_texto(valor)))
}

# Reglas de los campos: TRUE o el mensaje que ve el usuario
.sol_valida_documento <- function(tipo, valor) {
  documento <- .sol_documento(tipo, valor)
  # Las cédulas de diez cifras empiezan por 1; el NIT de una persona natural es su cédula
  patron <- switch(tipo, NIT = "^([1-9][0-9]{5,8}|1[0-9]{9})$",
                   CC = "^([1-9][0-9]{4,7}|1[0-9]{9})$", CE = "^[1-9][0-9]{4,9}$",
                   PASAPORTE = "^(?=.*[0-9])[A-Z0-9]{5,15}$", "^$")
  if (!grepl(patron, documento$numero, perl = TRUE)) {
    return(switch(tipo,
                  NIT = "NIT no válido",
                  CC = "Cédula no válida",
                  CE = "Cédula de extranjería no válida",
                  PASAPORTE = "Pasaporte no válido",
                  "Tipo de documento no válido"))
  }
  if (nzchar(documento$dv) && documento$dv != .sol_dv(documento$numero)) {
    return("Dígito de verificación incorrecto")
  }
  TRUE
}

.sol_valida_correo <- function(valor) {
  patron <- "^[A-Z0-9_%+'-]+(\\.[A-Z0-9_%+'-]+)*@([A-Z0-9]([A-Z0-9-]*[A-Z0-9])?\\.)+[A-Z]{2,}$"
  if (grepl(patron, toupper(.sol_texto(valor)))) return(TRUE)
  "Correo no válido"
}

# El celular es opcional; uno de otro país debe llevar su indicativo
.sol_valida_celular <- function(valor) {
  celular <- .sol_celular(valor)
  if (!nzchar(celular) || grepl("^(3[0-9]{9}|\\+(?!57)[1-9][0-9]{7,14})$", celular, perl = TRUE)) {
    return(TRUE)
  }
  "Celular no válido"
}

# Tabla de requisitos: consecutivo, nombre, casilla para incluirlo y días de vigencia
.sol_documentos_ui <- function(requisitos, input, ns) {
  filas <- lapply(seq_len(nrow(requisitos)), function(i) {
    nombre <- requisitos$NombreRequisito[i]
    id_doc <- paste0("doc_", requisitos$CodigoRequisito[i])
    id_vig <- paste0("vig_", requisitos$CodigoRequisito[i])
    # Alto fijo: la fila no cambia cuando el campo de días se oculta o no aplica
    tags$tr(
      style = "height: 44px;",
      tags$td(class = "align-middle border-0 text-center", i),
      tags$td(class = "align-middle border-0", nombre),
      tags$td(class = "align-middle border-0 text-center",
              racafeForms::racafeInputCheckbox(id_doc,
                                               tags$span(class = "sr-only", "Incluir", nombre),
                                               value = input[[id_doc]] %||% TRUE, ns = ns)),
      tags$td(
        class = "align-middle border-0",
        if (requisitos$TipoRequisito[i] == "DOCUMENTO") {
          conditionalPanel(
            sprintf("input['%s']", id_doc), ns = ns,
            racafeForms::racafeInputNumeric(id_vig, paste("Vigencia en días de", nombre),
                                            value = input[[id_vig]] %||% .SOL_VIGENCIA_DOCUMENTO,
                                            format = "integer", min = 0,
                                            max = .SOL_MAX_VIGENCIA_DOCUMENTO, ns = ns)
          )
        } else tags$div(class = "text-right", "No aplica")
      )
    )
  })
  tabla <- tags$table(
    class = "rf-table",
    tags$thead(tags$tr(tags$th(scope = "col", class = "text-center", "#"),
                       tags$th(scope = "col", "Documento"),
                       tags$th(scope = "col", class = "text-center text-nowrap", "Incluir"),
                       tags$th(scope = "col", class = "text-right text-nowrap",
                               "Vigencia (días)"))),
    tags$tbody(filas)
  )
  # Los encabezados reemplazan las etiquetas, que quedan solo para lectores de pantalla
  tabla <- htmltools::tagQuery(tabla)$
    find("label")$addClass("mb-0")$resetSelected()$
    find(".control-label")$addClass("sr-only")$resetSelected()$
    find(".form-group")$addClass("mb-0")$allTags()
  tagList(
    tags$div(class = "rf-summary-table", tabla),
    tags$small(class = "rf-help d-block mt-2 mb-3",
               "Vigencia: máximo de días desde la expedición. 0 acepta cualquier fecha.")
  )
}

# Convierte los datos capturados al contrato de terceros
.sol_datos_tercero <- function(datos) {
  list(TipoPersona = if (identical(datos$tipo_documento, "NIT")) "JURIDICA" else "NATURAL",
       TipoIdentificacion = datos$tipo_documento,
       NumeroIdentificacion = datos$numero_documento,
       DigitoVerificacion = datos$digito_verificacion,
       NombreRazonSocial = datos$nombre,
       NombreContacto = datos$nombre,
       CorreoContacto = datos$correo,
       Telefono = datos$celular %||% "",
       TipoTercero = "PROVEEDOR",
       Pais = "CO",
       Ciudad = "",
       Observaciones = "")
}

# Vencimiento en hora de Colombia
.sol_formatear_vencimiento <- function(fecha) {
  format(fecha, "%d/%m/%Y %I:%M %p", tz = "America/Bogota")
}

# Nombres visibles de los requisitos, con la vigencia exigida
.sol_nombres_documentos <- function(codigos, vigencias = integer()) {
  requisitos <- ListarRequisitosDisponibles()
  nombres <- requisitos$NombreRequisito[match(codigos, requisitos$CodigoRequisito)]
  dias <- unname(vigencias[codigos])
  nombres <- ifelse(!is.na(nombres) & !is.na(dias) & dias > 0L,
                    sprintf("%s, con fecha de expedición no mayor a %d %s", nombres, dias,
                            ifelse(dias == 1L, "día", "días")), nombres)
  unique(nombres[!is.na(nombres)])
}

# Contenido del correo de invitación
.sol_datos_correo <- function(datos, enlace, vencimiento) {
  list(
    asunto = "Racafé | Solicitud de documentación para creación de tercero",
    preencabezado = "Documentación para creación de tercero",
    categoria = "Gestión de terceros",
    bloques = list(
      list(tipo = "saludo", nombre = datos$nombre),
      list(tipo = "parrafo",
           texto = paste(
             "Racafé & Cía. S.C.A. adelanta el proceso de creación o actualización de su registro",
             "como tercero. Para continuar, le solicitamos diligenciar o adjuntar los documentos",
             "que se relacionan a continuación."
           )),
      list(tipo = "lista", titulo = "Documentos requeridos:",
           items = .sol_nombres_documentos(datos$documentos, datos$vigencias)),
      list(tipo = "parrafo",
           texto = paste(
             "Para proteger su información, el ingreso requiere un código de verificación que",
             "confirma la identidad del destinatario."
           )),
      # Mismos pasos y nombres de botones que muestra el portal
      list(tipo = "lista", titulo = "Procedimiento de ingreso:",
           items = c(
             "Abra la solicitud mediante el botón incluido en este correo.",
             paste0("Seleccione **Enviar código**. El código, de seis dígitos, llegará en un ",
                    "correo independiente a ", datos$correo, "."),
             paste("Ingrese el código en la página para consultar, diligenciar y enviar los",
                   "documentos. Si el código vence, seleccione **Reenviar código**.")
           )),
      list(tipo = "boton", etiqueta = "Abrir solicitud de documentación", enlace = enlace),
      list(tipo = "destacado",
           texto = paste("Enlace disponible hasta:", vencimiento, "(hora de Colombia).")),
      list(tipo = "parrafo",
           texto = paste(
             "El enlace y el código de verificación son personales e intransferibles. Le",
             "solicitamos no compartirlos con otras personas."
           )),
      list(tipo = "parrafo", texto = "Agradecemos su atención y colaboración."),
      list(tipo = "parrafo", texto = "Cordialmente,")
    )
  )
}

# Correo listo para enviar o previsualizar
.sol_render_correo <- function(datos, enlace, vencimiento) {
  racafeMail::racafeMailRender("personalizado", .sol_datos_correo(datos, enlace, vencimiento),
                               config = racafeMail::racafeMailConfig())
}

# Informa el resultado de copiar al portapapeles
.sol_notificar_copia <- function(session, resultado, tipo = c("qr", "enlace")) {
  tipo <- match.arg(tipo)
  textos <- switch(tipo,
                   qr = c("Código QR copiado", "El código QR fue copiado al portapapeles."),
                   enlace = c("Enlace copiado", "El enlace fue copiado al portapapeles."))
  if (isTRUE(resultado$success)) {
    racafeForms::racafeNotify(session, textos[1L], textos[2L], type = "success")
  } else {
    racafeForms::racafeNotify(session, "No fue posible copiar",
                              "Revise los permisos del portapapeles.", type = "error")
  }
  invisible(NULL)
}

# Registra el canal compartido y actualiza el vencimiento
.sol_registrar_comparticion <- function(resultado, usuario, tipo = c("qr", "enlace")) {
  tipo <- match.arg(tipo)
  canal <- if (tipo == "qr") "QR" else "ENLACE"
  asunto <- if (tipo == "qr") "Código QR copiado" else "Enlace copiado"
  detalle <- paste(asunto, "para compartir con el tercero.")

  RegistrarEnvioSolicitud(resultado$codigo, usuario, resultado$datos$vigencia_dias, canal = canal)
  RegistrarComunicacionSolicitud(
    resultado$codigo, resultado$correo_destino, asunto, "COPIADO", usuario,
    detalle = detalle, canal = canal
  )
  solicitudes <- ListarSolicitudes()
  solicitud <- solicitudes[match(resultado$codigo, solicitudes$CodigoSolicitud), ]
  resultado$vencimiento <- .sol_formatear_vencimiento(solicitud$VenceEn)
  resultado
}

# Crea tercero y solicitud, y prepara lo necesario para compartirla
.sol_crear <- function(datos, usuario) {
  # Otra persona pudo crear una solicitud para el NIT después de la confirmación
  repetir_nit <- isTRUE(datos$repetir_nit)
  if (!repetir_nit && !is.null(.sol_solicitudes_nit(datos))) {
    stop("El NIT ", datos$numero_documento, " ya tiene solicitudes. ",
         "Vuelva a intentarlo para confirmar.", call. = FALSE)
  }
  tercero <- CrearTercero(.sol_datos_tercero(datos), usuario)
  codigo <- CrearSolicitud(tercero, "VINCULACION", usuario, datos$documentos,
                           datos$vigencias, repetir_nit = repetir_nit)
  enlace <- ConstruirEnlaceSolicitud(codigo)
  vencimiento <- .sol_formatear_vencimiento(
    as.POSIXct(Sys.time(), tz = "UTC") + as.difftime(datos$vigencia_dias, units = "days")
  )
  list(codigo = codigo, datos = datos, correo_destino = datos$correo, enlace = enlace,
       vencimiento = vencimiento, correo = .sol_render_correo(datos, enlace, vencimiento),
       qr = .sol_qr_data_uri(enlace), estado_correo = "PENDIENTE",
       detalle_correo = "El correo aún no se ha enviado.")
}

# Solicitudes de un NIT ya registrado, de la más reciente a la más antigua
.sol_solicitudes_nit <- function(datos) {
  if (!identical(datos$tipo_documento, "NIT")) return(NULL)
  # Antes el dígito de verificación podía quedar unido al número
  numero <- paste0(datos$numero_documento, c("", .sol_dv(datos$numero_documento)))
  terceros <- ListarTerceros()
  codigos <- terceros$CodigoTercero[
    terceros$TipoIdentificacion == "NIT" &
      toupper(gsub("[^A-Za-z0-9]", "", terceros$NumeroIdentificacion)) %in% numero
  ]
  if (!length(codigos)) return(NULL)
  solicitudes <- ListarSolicitudes()
  existentes <- solicitudes[solicitudes$CodigoTercero %in% codigos, , drop = FALSE]
  if (!nrow(existentes)) return(NULL)
  existentes[order(existentes$CreadoEn, decreasing = TRUE), , drop = FALSE]
}

# Advertencia para confirmar otra solicitud del mismo NIT
.sol_aviso_nit <- function(datos, existentes) {
  terceros <- ListarTerceros()
  correo <- terceros$CorreoContacto[terceros$TipoIdentificacion == "NIT" &
                                      terceros$NumeroIdentificacion == datos$numero_documento]
  # Las solicitudes anteriores del tercero también usarán el correo nuevo
  aviso_correo <- if (length(correo) && !identical(correo[1L], datos$correo)) {
    sprintf(paste0(" El correo registrado cambiará de %s a %s y allí llegarán los códigos de ",
                   "acceso, también los de solicitudes anteriores."), correo[1L], datos$correo)
  }
  cantidad <- nrow(existentes)
  paste0("El NIT ", datos$numero_documento, " ya tiene ", cantidad,
         if (cantidad == 1L) " solicitud: " else " solicitudes; la más reciente es ",
         existentes$CodigoSolicitud[1L], ", creada el ",
         format(existentes$CreadoEn[1L], "%d/%m/%Y", tz = "America/Bogota"), ".", aviso_correo,
         " ¿Desea crear otra solicitud para ", datos$nombre, "?")
}

# Marca las filas cuyo NIT ya tiene solicitudes; una fila repetida en el archivo no se marca
.sol_marcar_nit_repetidos <- function(datos) {
  filas <- lapply(seq_len(nrow(datos)), function(i) .sol_fila_masiva(datos, i))
  numeros <- vapply(filas, `[[`, character(1), "numero_documento")
  datos$RepetirNIT <- !duplicated(numeros) & vapply(filas, function(fila) {
    !any(.sol_validar(fila)) && !is.null(.sol_solicitudes_nit(fila))
  }, logical(1))
  list(datos = datos, repetidos = numeros[datos$RepetirNIT])
}

# Envía el correo y registra el resultado, incluso si falla
.sol_enviar <- function(resultado, usuario) {
  vencimiento <- resultado$vencimiento
  correo <- .sol_render_correo(resultado$datos, resultado$enlace, vencimiento)
  config <- racafeMail::racafeMailConfig()
  error_envio <- NULL
  tryCatch(racafeMail::racafeMailEnviar(
             para = resultado$correo_destino, plantilla = "personalizado",
             datos = .sol_datos_correo(resultado$datos, resultado$enlace, vencimiento),
             config = config
           ),
           error = function(e) error_envio <<- conditionMessage(e))
  estado <- if (is.null(error_envio)) "ENVIADO" else "ERROR"
  detalle <- error_envio %||% "Correo enviado correctamente."
  if (identical(estado, "ENVIADO")) {
    RegistrarEnvioSolicitud(resultado$codigo, usuario, resultado$datos$vigencia_dias,
                            canal = "CORREO")
    solicitudes <- ListarSolicitudes()
    solicitud <- solicitudes[match(resultado$codigo, solicitudes$CodigoSolicitud), ]
    vencimiento <- .sol_formatear_vencimiento(solicitud$VenceEn)
    correo <- .sol_render_correo(resultado$datos, resultado$enlace, vencimiento)
  }
  RegistrarComunicacionSolicitud(resultado$codigo, resultado$correo_destino, correo$asunto,
                                 estado, usuario, detalle = detalle)
  resultado$vencimiento <- vencimiento
  resultado$correo <- correo
  resultado$estado_correo <- estado
  resultado$detalle_correo <- detalle
  resultado
}

# Datos del formulario individual
.sol_datos_individuales <- function(input) {
  requisitos <- ListarRequisitosDisponibles()
  incluidos <- vapply(requisitos$CodigoRequisito,
                      function(x) isTRUE(input[[paste0("doc_", x)]]), logical(1))
  requisitos <- requisitos[incluidos, ]
  con_vigencia <- requisitos$CodigoRequisito[requisitos$TipoRequisito == "DOCUMENTO"]
  tipo <- .sol_texto(input$tipo_documento)
  documento <- .sol_documento(tipo, input$numero_documento)
  list(nombre = .sol_texto(input$nombre), tipo_documento = tipo,
       numero_documento = documento$numero, digito_verificacion = documento$dv,
       correo = tolower(.sol_texto(input$correo)),
       celular = .sol_celular(input$celular),
       documentos = requisitos$CodigoRequisito,
       vigencias = vapply(con_vigencia, function(x) .sol_entero(input[[paste0("vig_", x)]]),
                          integer(1)),
       vigencia_dias = suppressWarnings(as.integer(input$vigencia_dias)))
}

# Condiciones de error de una solicitud
.sol_validar <- function(datos) {
  documento <- paste(c(datos$numero_documento,
                       datos$digito_verificacion[nzchar(datos$digito_verificacion)]),
                     collapse = "-")
  fallas <- Filter(is.character, list(.sol_valida_documento(datos$tipo_documento, documento),
                                      .sol_valida_correo(datos$correo),
                                      .sol_valida_celular(datos$celular)))
  c(
    "El nombre es obligatorio" = !nzchar(datos$nombre),
    stats::setNames(rep(TRUE, length(fallas)), unlist(fallas)),
    "Seleccione al menos un documento" = !length(datos$documentos),
    "Los días desde la expedición deben estar entre 0 y 365" = anyNA(datos$vigencias) ||
      any(datos$vigencias < 0L | datos$vigencias > .SOL_MAX_VIGENCIA_DOCUMENTO),
    "La vigencia del enlace debe estar entre 1 y 30 días" = is.na(datos$vigencia_dias) ||
      datos$vigencia_dias < 1L || datos$vigencia_dias > 30L
  )
}

# Lee y valida el Excel de solicitudes masivas
.sol_leer_masivas <- function(archivo) {
  validacion <- racafeForms::racafeValidateInputFile(archivo, accept = ".xlsx",
                                                     max_size = .SOL_MAX_ARCHIVO)
  if (!validacion$valid) stop(paste(validacion$errors, collapse = " "), call. = FALSE)
  datos <- openxlsx::read.xlsx(archivo$datapath, sheet = 1, check.names = FALSE)
  faltantes <- setdiff(.SOL_COLUMNAS_MASIVAS, names(datos))
  if (length(faltantes)) stop("Faltan columnas: ", paste(faltantes, collapse = ", "), call. = FALSE)
  if (!nrow(datos) || nrow(datos) > .SOL_MAX_FILAS) {
    stop("El archivo debe contener entre 1 y 100 filas.", call. = FALSE)
  }
  datos
}

# Convierte una fila del Excel en los datos de una solicitud
.sol_fila_masiva <- function(datos, i) {
  valor_documentos <- as.character(datos$Documentos[i] %||% "")
  tokens <- toupper(trimws(unlist(strsplit(valor_documentos, "[|,;]"))))
  # Cada documento admite sus días de vigencia después de dos puntos: RUT:30
  nombres <- trimws(sub(":.*$", "", tokens))
  codigos <- ifelse(nombres %in% names(.SOL_MAPA_DOCUMENTOS),
                    unname(.SOL_MAPA_DOCUMENTOS[nombres]), nombres)
  dias <- ifelse(grepl(":", tokens), .sol_entero(sub("^[^:]*:", "", tokens)),
                 .SOL_VIGENCIA_DOCUMENTO)
  requisitos <- ListarRequisitosDisponibles()
  documentos <- unique(codigos[codigos %in% requisitos$CodigoRequisito])
  if (!length(documentos)) documentos <- requisitos$CodigoRequisito
  con_vigencia <- intersect(documentos,
                            requisitos$CodigoRequisito[requisitos$TipoRequisito == "DOCUMENTO"])
  posicion <- match(con_vigencia, codigos)
  vigencias <- stats::setNames(ifelse(is.na(posicion), .SOL_VIGENCIA_DOCUMENTO, dias[posicion]),
                               con_vigencia)
  vigencia <- suppressWarnings(as.integer(datos$VigenciaDias[i] %||% DOCUMENTOS_VIGENCIA_DIAS))
  if (is.na(vigencia)) vigencia <- DOCUMENTOS_VIGENCIA_DIAS
  tipo <- toupper(.sol_texto(datos$TipoDocumento[i]))
  documento <- .sol_documento(tipo, datos$NumeroDocumento[i])
  list(nombre = .sol_texto(datos$Nombre[i]), tipo_documento = tipo,
       numero_documento = documento$numero, digito_verificacion = documento$dv,
       correo = tolower(.sol_texto(datos$Correo[i])),
       celular = .sol_celular(datos[["Celular"]][i]),
       documentos = documentos, vigencias = vigencias, vigencia_dias = vigencia,
       repetir_nit = isTRUE(datos$RepetirNIT[i]))
}

# Notifica cada condición incumplida
.sol_mostrar_errores <- function(condiciones) {
  sapply(names(condiciones)[condiciones], function(mensaje) {
    racafeForms::racafeNotify(getDefaultReactiveDomain(), mensaje, type = "error")
  })
  invisible(NULL)
}
