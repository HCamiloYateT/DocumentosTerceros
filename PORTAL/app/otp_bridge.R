# Puente mínimo entre FastAPI y los índices RDS de DocumentosTerceros ----
# Señala un error en lugar de usar quit(), que omite on.exit() y dejaría el bloqueo puesto
.bridge_fail <- function(code) {
  clases <- c("bridge_error", "error", "condition")
  stop(structure(list(message = code, call = NULL), class = clases))
}

# Lee un índice o informa que los datos no están disponibles
.bridge_read <- function(path) {
  tryCatch(readRDS(path), error = function(e) .bridge_fail("DATA_UNAVAILABLE"))
}

# Solicitud vigente con su tercero y requisitos
.bridge_request <- function(code, data_path, allow_completed = FALSE) {
  if (!grepl("^SOL-[0-9]{4}-[0-9]{6}$", code)) .bridge_fail("INVALID_INPUT")
  indices <- file.path(data_path, "indices")
  solicitudes <- .bridge_read(file.path(indices, "solicitudes.rds"))
  terceros <- .bridge_read(file.path(indices, "terceros.rds"))
  requisitos <- .bridge_read(file.path(indices, "requisitos.rds"))

  solicitud <- solicitudes[solicitudes$CodigoSolicitud == code, , drop = FALSE]
  if (nrow(solicitud) != 1L) .bridge_fail("REQUEST_NOT_AVAILABLE")
  vence <- solicitud$VenceEn[[1L]]
  enviado <- solicitud$EnviadoEn[[1L]]
  estado <- as.character(solicitud$Estado[[1L]])
  if (identical(estado, "RECIBIDA") && !isTRUE(allow_completed)) .bridge_fail("REQUEST_COMPLETED")
  if (is.na(enviado) || is.na(vence) || vence <= Sys.time() ||
      estado %in% c("VENCIDA", "CANCELADA", "RECHAZADA")) {
    .bridge_fail("REQUEST_NOT_AVAILABLE")
  }

  tercero <- terceros[terceros$CodigoTercero == solicitud$CodigoTercero[[1L]], , drop = FALSE]
  if (nrow(tercero) != 1L) .bridge_fail("REQUEST_NOT_AVAILABLE")
  req <- requisitos[requisitos$CodigoSolicitud == code, , drop = FALSE]
  list(solicitud = solicitud, tercero = tercero, requisitos = req)
}

# Formulario activo de la solicitud y respuestas guardadas
.bridge_form <- function(code, form_code, data_path) {
  data <- .bridge_request(code, data_path)
  req <- data$requisitos[data$requisitos$CodigoRequisito == form_code &
                           data$requisitos$TipoRequisito == "FORMULARIO",
                         ,
                         drop = FALSE]
  if (nrow(req) != 1L) .bridge_fail("FORM_NOT_AVAILABLE")

  catalog_path <- file.path(data_path, "catalogos", "formularios.json")
  if (!file.exists(catalog_path)) .bridge_fail("FORM_NOT_AVAILABLE")
  catalog <- tryCatch(jsonlite::fromJSON(catalog_path, simplifyVector = FALSE),
                      error = function(e) .bridge_fail("DATA_UNAVAILABLE"))
  forms <- catalog$formularios
  if (!is.list(forms)) .bridge_fail("DATA_UNAVAILABLE")
  indexes <- which(vapply(forms, function(x) identical(x$codigo, form_code) && isTRUE(x$activo),
                          logical(1)))
  if (length(indexes) != 1L) .bridge_fail("FORM_NOT_AVAILABLE")

  response_path <- file.path(data_path, "solicitudes", code, "formularios", form_code,
                             "respuesta.json")
  answers <- if (file.exists(response_path)) {
    tryCatch(jsonlite::fromJSON(response_path, simplifyVector = FALSE), error = function(e) NULL)
  } else {
    NULL
  }
  list(formulario = forms[[indexes]], respuestas = answers)
}

# Valida las respuestas contra la definición del formulario
.bridge_validate_answers <- function(form, answers) {
  if (!is.list(answers) || is.null(names(answers)) || any(!nzchar(names(answers)))) {
    .bridge_fail("FORM_INVALID")
  }
  fields <- form$formulario$campos
  if (is.null(fields) || !length(fields)) fields <- form$formulario$finalidades
  required_yes <- c("FINALIDAD_01", "FINALIDAD_02")
  codes <- vapply(fields, `[[`, character(1), "codigo")
  if (length(setdiff(names(answers), codes))) .bridge_fail("FORM_INVALID")
  for (field in fields) {
    raw_value <- answers[[field$codigo]]
    type <- if (is.null(field$tipo)) "SI_NO" else toupper(field$tipo)
    required <- if (is.null(field$obligatorio)) TRUE else isTRUE(field$obligatorio)
    allowed_text <- if (is.null(field$valores_permitidos)) "" else field$valores_permitidos
    allowed <- trimws(strsplit(allowed_text, "|", fixed = TRUE)[[1L]])
    allowed <- toupper(allowed[nzchar(allowed)])
    required_value <- if (is.null(field$valor_requerido)) "" else {
      toupper(trimws(as.character(field$valor_requerido)))
    }
    if (identical(type, "SI_NO")) {
      value <- if (is.null(raw_value)) "" else toupper(trimws(as.character(raw_value)))
      if (length(value) != 1L || (nzchar(value) && !value %in% c("SI", "NO")) ||
          (required && !nzchar(value))) {
        .bridge_fail("FORM_INVALID")
      }
    } else if (identical(type, "TEXTO")) {
      value <- if (is.null(raw_value)) "" else trimws(as.character(raw_value))
      if (length(value) != 1L || (required && !nzchar(value))) .bridge_fail("FORM_INVALID")
    } else if (identical(type, "CASILLA")) {
      selected <- isTRUE(raw_value) || identical(toupper(as.character(raw_value)), "SI")
      value <- if (selected) "SI" else "NO"
      if (required && !selected && !nzchar(required_value)) .bridge_fail("FORM_INVALID")
    } else {
      .bridge_fail("FORM_INVALID")
    }
    if (length(allowed) && nzchar(value) && !toupper(value) %in% allowed) {
      .bridge_fail("FORM_INVALID")
    }
    if (nzchar(required_value) && !identical(toupper(value), required_value)) {
      .bridge_fail("FORM_INVALID")
    }
    if (field$codigo %in% required_yes && !identical(toupper(value), "SI")) {
      .bridge_fail("FORM_INVALID")
    }
  }
  invisible(TRUE)
}

# Escritura atómica de RDS
.bridge_write_rds <- function(object, path) {
  temporary <- tempfile(pattern = ".rds-", tmpdir = dirname(path), fileext = ".tmp")
  on.exit(if (file.exists(temporary)) unlink(temporary, force = TRUE), add = TRUE)
  saveRDS(object, temporary, compress = "xz", version = 3)
  if (!file.rename(temporary, path)) .bridge_fail("DATA_UNAVAILABLE")
}

# Escritura atómica de JSON
.bridge_write_json <- function(object, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  temporary <- tempfile(pattern = ".json-", tmpdir = dirname(path), fileext = ".tmp")
  on.exit(if (file.exists(temporary)) unlink(temporary, force = TRUE), add = TRUE)
  writeLines(jsonlite::toJSON(object, auto_unbox = TRUE, null = "null", na = "null", pretty = TRUE),
             temporary,
             useBytes = TRUE)
  if (!file.rename(temporary, path)) .bridge_fail("DATA_UNAVAILABLE")
}

# Guarda las respuestas y actualiza el avance con bloqueo exclusivo
.bridge_save_form <- function(code, form_code, answers_json, data_path) {
  form <- .bridge_form(code, form_code, data_path)
  answers <- tryCatch(jsonlite::fromJSON(answers_json, simplifyVector = FALSE),
                      error = function(e) .bridge_fail("FORM_INVALID"))
  .bridge_validate_answers(form, answers)

  lock <- file.path(data_path, "bloqueos", "persistencia.lock")
  started <- Sys.time()
  repeat {
    if (dir.create(lock, showWarnings = FALSE, recursive = FALSE)) break
    if (as.numeric(difftime(Sys.time(), started, units = "secs")) >= 10) {
      .bridge_fail("DATA_UNAVAILABLE")
    }
    Sys.sleep(0.1)
  }
  on.exit(if (dir.exists(lock)) unlink(lock, recursive = TRUE, force = TRUE), add = TRUE)

  now <- as.POSIXct(Sys.time(), tz = "UTC")
  response <- list(formulario = form_code,
                   version = as.integer(form$formulario$version),
                   respuestas = answers,
                   guardado_en = format(now, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
  request_dir <- file.path(data_path, "solicitudes", code)
  form_dir <- file.path(request_dir, "formularios", form_code)
  # El PDF nuevo reemplaza al anterior solo después de validar las respuestas
  pdf_nuevo <- file.path(form_dir, "formulario_nuevo.pdf")
  if (!file.rename(pdf_nuevo, file.path(form_dir, "formulario.pdf"))) {
    .bridge_fail("FORM_INVALID")
  }
  .bridge_write_json(response, file.path(form_dir, "respuesta.json"))

  index_path <- file.path(data_path, "indices", "requisitos.rds")
  requirements <- .bridge_read(index_path)
  selected <- requirements$CodigoSolicitud == code & requirements$CodigoRequisito == form_code
  if (sum(selected) != 1L) .bridge_fail("FORM_NOT_AVAILABLE")
  requirements$Estado[selected] <- "COMPLETADO"
  requirements$VersionVigente[selected] <- as.integer(form$formulario$version)
  requirements$RutaRelativa[selected] <- file.path(
    "solicitudes", code, "formularios", form_code, "formulario.pdf"
  )
  requirements$ActualizadoEn[selected] <- now
  .bridge_write_rds(requirements, index_path)

  local_requirements <- requirements[requirements$CodigoSolicitud == code, , drop = FALSE]
  .bridge_write_rds(local_requirements, file.path(request_dir, "requisitos.rds"))

  requests_path <- file.path(data_path, "indices", "solicitudes.rds")
  requests <- .bridge_read(requests_path)
  request_index <- which(requests$CodigoSolicitud == code)
  if (length(request_index) != 1L) .bridge_fail("REQUEST_NOT_AVAILABLE")
  complete <- sum(local_requirements$Estado == "COMPLETADO")
  total <- nrow(local_requirements)
  requests$RequisitosCompletos[request_index] <- complete
  requests$PorcentajeCompletitud[request_index] <-
    if (total) round(100 * complete / total, 1) else 0
  requests$UltimaActividadEn[request_index] <- now
  if (requests$Estado[request_index] %in% c("GENERADA", "ENVIADA")) {
    requests$Estado[request_index] <- "EN_DILIGENCIAMIENTO"
  }
  .bridge_write_rds(requests, requests_path)
  .bridge_write_rds(requests[request_index, , drop = FALSE],
                    file.path(request_dir, "solicitud.rds"))

  list(message = "Formulario guardado correctamente.")
}

# Plantilla mínima: el contenido ya incluye el diseño corporativo
.bridge_email_template <- function(title, html_header, html_body, html_footer, ...) html_body

# Verifica el expediente, lo envía por correo y cierra la solicitud
.bridge_finalize <- function(code, data_path) {
  data <- .bridge_request(code, data_path, allow_completed = TRUE)
  state <- as.character(data$solicitud$Estado[[1L]])
  if (identical(state, "RECIBIDA")) {
    return(list(message = "La solicitud ya había sido enviada para revisión."))
  }
  required <- as.logical(data$requisitos$Obligatorio)
  if (any(required & data$requisitos$Estado != "COMPLETADO")) .bridge_fail("REQUEST_INCOMPLETE")

  attachments <- character()
  names_out <- character()
  for (i in seq_len(nrow(data$requisitos))) {
    relative <- as.character(data$requisitos$RutaRelativa[[i]])
    requirement <- as.character(data$requisitos$CodigoRequisito[[i]])
    type <- as.character(data$requisitos$TipoRequisito[[i]])
    if (is.na(relative) || !nzchar(relative)) .bridge_fail("REQUEST_INCOMPLETE")
    path <- file.path(data_path, relative)
    files <- if (identical(type, "DOCUMENTO")) {
      c(file.path(path, "documento.pdf"), file.path(path, "resumen.xlsx"))
    } else {
      file.path(dirname(path), "formulario_firmado.pdf")
    }
    if (any(!file.exists(files))) .bridge_fail("REQUEST_INCOMPLETE")
    attachments <- c(attachments, files)
    names_out <- c(names_out, paste(code, requirement, basename(files), sep = "_"))
  }

  package <- file.path(data_path, "solicitudes", code, "entregas",
                       paste0("expediente_", code, ".zip"))
  if (!file.exists(package)) .bridge_fail("REQUEST_INCOMPLETE")
  attachments <- package
  names_out <- basename(package)

  config <- tryCatch(racafeMail::racafeMailConfig(), error = function(e) NULL)
  if (is.null(config)) .bridge_fail("EMAIL_FAILED")
  recipient <- "hcyate@racafe.com"
  name <- trimws(as.character(data$tercero$NombreRazonSocial[[1L]]))
  if (!nzchar(name)) name <- "tercero"

  sent <- tryCatch({
    content <- racafeMail::racafeMailRender(
      "personalizado",
      list(
        asunto = paste("Documentación de terceros", code, sep = " | "),
        preencabezado = "Expediente documental recibido",
        categoria = "Documentos de terceros",
        bloques = list(
          list(tipo = "saludo", nombre = name),
          list(tipo = "parrafo", texto = paste(
            "Se completó la solicitud documental", code,
            paste(
              "para revisión. Se adjunta un expediente comprimido con los documentos originales,",
              "las extracciones estructuradas y los formularios firmados."
            )
          )),
          list(tipo = "destacado", texto = paste("Solicitud:", code))
        )
      ),
      config = config
    )
    email <- blastula::compose_email(
      body = htmltools::HTML(content$html), template = .bridge_email_template
    )
    for (i in seq_along(attachments)) {
      email <- blastula::add_attachment(email, attachments[[i]], filename = names_out[[i]])
    }
    blastula::smtp_send(
      email = email, from = config$remitente, to = recipient, subject = content$asunto,
      credentials = blastula::creds_file(file = config$credenciales), verbose = FALSE
    )
    TRUE
  }, error = function(e) FALSE)
  if (!sent) .bridge_fail("EMAIL_FAILED")

  lock <- file.path(data_path, "bloqueos", "persistencia.lock")
  started <- Sys.time()
  repeat {
    if (dir.create(lock, showWarnings = FALSE, recursive = FALSE)) break
    if (as.numeric(difftime(Sys.time(), started, units = "secs")) >= 10) {
      .bridge_fail("DATA_UNAVAILABLE")
    }
    Sys.sleep(0.1)
  }
  on.exit(if (dir.exists(lock)) unlink(lock, recursive = TRUE, force = TRUE), add = TRUE)

  now <- as.POSIXct(Sys.time(), tz = "UTC")
  requests_path <- file.path(data_path, "indices", "solicitudes.rds")
  requests <- .bridge_read(requests_path)
  index <- which(requests$CodigoSolicitud == code)
  if (length(index) != 1L) .bridge_fail("REQUEST_NOT_AVAILABLE")
  requests$Estado[index] <- "RECIBIDA"
  requests$UltimaActividadEn[index] <- now
  .bridge_write_rds(requests, requests_path)
  request_dir <- file.path(data_path, "solicitudes", code)
  .bridge_write_rds(requests[index, , drop = FALSE], file.path(request_dir, "solicitud.rds"))

  events_path <- file.path(request_dir, "comunicaciones", "eventos.rds")
  events <- if (file.exists(events_path)) .bridge_read(events_path) else data.frame()
  event <- data.frame(
    CodigoSolicitud = code, Canal = "CORREO", Destinatario = tolower(recipient),
    Asunto = paste("Documentación de terceros", code, sep = " | "), Estado = "RECIBIDA",
    Detalle = "Expediente documental enviado con sus anexos.", RegistradoEn = now,
    RegistradoPor = "TERCERO", stringsAsFactors = FALSE
  )
  .bridge_write_rds(rbind(events, event), events_path)
  list(message = "Documentación enviada correctamente para revisión.", destinatario = recipient)
}

# Atiende la operación recibida por la entrada estándar
.bridge_main <- function() {
  connection <- file("stdin", open = "r", encoding = "UTF-8")
  on.exit(close(connection), add = TRUE)
  fields <- readLines(connection, warn = FALSE)
  if (!length(fields)) .bridge_fail("INVALID_INPUT")

  data_path <- Sys.getenv("DOCUMENTOS_DATA_PATH", "")
  if (!nzchar(data_path) || !dir.exists(data_path)) .bridge_fail("DATA_UNAVAILABLE")
  data_path <- normalizePath(data_path, winslash = "/", mustWork = TRUE)
  operation <- fields[[1L]]

  if (identical(operation, "otp_send")) {
    if (length(fields) != 4L) .bridge_fail("INVALID_INPUT")
    code <- trimws(fields[[2L]])
    otp <- trimws(fields[[3L]])
    minutes <- suppressWarnings(as.integer(fields[[4L]]))
    if (!grepl("^[0-9]{6}$", otp) || is.na(minutes) || minutes < 1L) {
      .bridge_fail("INVALID_INPUT")
    }
    data <- .bridge_request(code, data_path)
    email <- tolower(trimws(as.character(data$tercero$CorreoContacto[[1L]])))
    name <- trimws(as.character(data$tercero$NombreContacto[[1L]]))
    if (is.na(email) || !grepl("^[^@[:space:]]+@[^@[:space:]]+\\.[^@[:space:]]+$", email)) {
      .bridge_fail("EMAIL_FAILED")
    }
    if (is.na(name) || !nzchar(name)) {
      name <- trimws(as.character(data$tercero$NombreRazonSocial[[1L]]))
    }
    if (is.na(name)) name <- ""
    sent <- tryCatch({
      suppressMessages(racafeMail::racafeMailOTP(
        para = email, codigo = otp, nombre = name, minutos = minutes
      ))
      TRUE
    }, error = function(e) FALSE)
    if (!sent) .bridge_fail("EMAIL_FAILED")
    cat("OK\n")
    return(invisible(NULL))
  }

  if (identical(operation, "request")) {
    if (length(fields) != 2L) .bridge_fail("INVALID_INPUT")
    code <- trimws(fields[[2L]])
    data <- .bridge_request(code, data_path)
    req <- lapply(seq_len(nrow(data$requisitos)), function(i) {
      relative <- as.character(data$requisitos$RutaRelativa[[i]])
      metadata_path <- file.path(data_path, relative, "extraccion.json")
      administrators <- if (identical(as.character(data$requisitos$TipoRequisito[[i]]),
                                      "DOCUMENTO") &&
                            !is.na(relative) && nzchar(relative) && file.exists(metadata_path)) {
        metadata <- tryCatch(jsonlite::fromJSON(metadata_path, simplifyVector = TRUE),
                             error = function(e) NULL)
        if (is.null(metadata)) NA_integer_ else as.integer(metadata$administradores)
      } else {
        NA_integer_
      }
      list(codigo = as.character(data$requisitos$CodigoRequisito[[i]]),
           tipo = as.character(data$requisitos$TipoRequisito[[i]]),
           nombre = as.character(data$requisitos$NombreRequisito[[i]]),
           estado = as.character(data$requisitos$Estado[[i]]),
           # Los índices anteriores no tienen vigencia exigida
           vigencia_dias = if ("VigenciaDias" %in% names(data$requisitos)) {
             data$requisitos$VigenciaDias[[i]]
           } else NA_integer_,
           administradores = administrators)
    })
    payload <- list(
      codigo_solicitud = code,
      vence_en = format(as.POSIXct(data$solicitud$VenceEn[[1L]], tz = "UTC"),
                        "%Y-%m-%dT%H:%M:%SZ",
                        tz = "UTC"),
      tercero = list(tipo_identificacion = as.character(data$tercero$TipoIdentificacion[[1L]]),
                     numero_identificacion = as.character(data$tercero$NumeroIdentificacion[[1L]]),
                     nombre_razon_social = as.character(data$tercero$NombreRazonSocial[[1L]])),
      requisitos = unname(req)
    )
    cat("JSON\n",
        jsonlite::toJSON(payload, auto_unbox = TRUE, null = "null", na = "null"),
        "\n",
        sep = "")
    return(invisible(NULL))
  }

  if (identical(operation, "form")) {
    if (length(fields) != 3L) .bridge_fail("INVALID_INPUT")
    payload <- .bridge_form(trimws(fields[[2L]]), trimws(fields[[3L]]), data_path)
    cat("JSON\n",
        jsonlite::toJSON(payload, auto_unbox = TRUE, null = "null", na = "null"),
        "\n",
        sep = "")
    return(invisible(NULL))
  }

  if (identical(operation, "form_save")) {
    if (length(fields) != 4L) .bridge_fail("INVALID_INPUT")
    payload <- .bridge_save_form(trimws(fields[[2L]]), trimws(fields[[3L]]), fields[[4L]],
                                 data_path)
    cat("JSON\n",
        jsonlite::toJSON(payload, auto_unbox = TRUE, null = "null", na = "null"),
        "\n",
        sep = "")
    return(invisible(NULL))
  }

  if (identical(operation, "finalize")) {
    if (length(fields) != 2L) .bridge_fail("INVALID_INPUT")
    payload <- .bridge_finalize(trimws(fields[[2L]]), data_path)
    cat("JSON\n",
        jsonlite::toJSON(payload, auto_unbox = TRUE, null = "null", na = "null"),
        "\n",
        sep = "")
    return(invisible(NULL))
  }

  .bridge_fail("INVALID_INPUT")
}

# Ejecución ----
# Traduce los errores al protocolo que espera el portal
status <- tryCatch({
  .bridge_main()
  0L
}, bridge_error = function(e) {
  cat("ERROR\n", conditionMessage(e), "\n", sep = "")
  2L
}, error = function(e) {
  cat("ERROR\nBRIDGE_ERROR\n")
  1L
})
quit(save = "no", status = status, runLast = FALSE)
