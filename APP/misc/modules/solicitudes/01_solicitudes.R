# Módulo de solicitudes ----
## UI ----
# Formulario individual y panel para compartir
.sol_individual_ui <- function(ns) {
  tagList(
    tags$div(class = "documentos-cajas-row"),
    fluidRow(
      column(
        width = 6,
        racafeForms::racafePanel(
          "Datos del tercero",
          racafeForms::racafeForm(
            id = "solicitud_individual", ns = ns, variant = "plain",
            racafeForms::racafeInputText("nombre", "Nombre completo o razón social",
                                         placeholder = "Empresa Ejemplo SAS",
                                         required = TRUE, ns = ns),
            racafeForms::racafeFormRow(
              columns = 2, responsive = "auto",
              racafeForms::racafeInputSelect("tipo_documento", "Tipo de documento",
                                             choices = .SOL_TIPOS_DOCUMENTO, selected = "NIT",
                                             empty = FALSE, ns = ns),
              racafeForms::racafeInputText("numero_documento", "Número de documento",
                                           placeholder = .SOL_EJEMPLOS_DOCUMENTO[["NIT"]],
                                           required = TRUE, ns = ns)
            ),
            racafeForms::racafeFormRow(
              columns = 2, responsive = "auto",
              racafeForms::racafeInputText("correo", "Correo electrónico", type = "email",
                                           placeholder = "nombre@empresa.com",
                                           required = TRUE, ns = ns),
              racafeForms::racafeInputText("celular", "Celular", type = "tel",
                                           placeholder = "3001234567", ns = ns)
            ),
            racafeForms::racafeFormGroup(title = "Documentos a incluir", spaced = TRUE,
                                         uiOutput(ns("documentos"))),
            racafeForms::racafeInputNumeric("vigencia_dias", "Vigencia del enlace en días",
                                            value = DOCUMENTOS_VIGENCIA_DIAS, format = "integer",
                                            min = 1, max = 30, ns = ns),
            racafeForms::racafeFormFooter(
              racafeForms::racafeButton("crear_solicitud", "Crear solicitud",
                                        icon = "folder-plus", ns = ns)
            )
          )
        )
      ),
      column(width = 6, uiOutput(ns("compartir_individual")))
    )
  )
}

# Carga masiva desde Excel
.sol_masiva_ui <- function(ns) {
  columnas <- list(
    list("Nombre", "Nombre completo o razón social", "Empresa Ejemplo SAS"),
    list("TipoDocumento", paste(.SOL_TIPOS_DOCUMENTO, collapse = ", "), "NIT"),
    list("NumeroDocumento", "Número del tercero", .SOL_EJEMPLOS_DOCUMENTO[["NIT"]]),
    list("Correo", "Recibe la invitación y el código", "nombre@empresa.com"),
    list("Celular", "Opcional", "3001234567"),
    list("Documentos", "Documentos y vigencia en días. Vacío: todos",
         "RUT:30|CERL:60|HABEAS"),
    list("VigenciaDias", paste0("Días del enlace. Vacío: ", DOCUMENTOS_VIGENCIA_DIAS), "7")
  )
  tagList(
    tags$div(class = "documentos-cajas-row"),
    fluidRow(
      column(
        width = 6,
        racafeForms::racafePanel(
          "Archivo de solicitudes",
          racafeForms::racafeForm(
            id = "solicitud_masiva", ns = ns, variant = "plain",
            racafeForms::racafeInputFile("archivo_masivo", "Archivo Excel", accept = ".xlsx",
                                         max_size = .SOL_MAX_ARCHIVO,
                                         help = "Máximo 100 solicitudes por archivo.", ns = ns),
            racafeForms::racafeFormGroup(
              title = "Columnas del archivo", spaced = TRUE,
              racafeForms::racafeTable(c("Columna", "Contenido", "Ejemplo"), columnas, wrap = 2L),
              tags$small(class = "rf-help d-block mt-2 mb-3",
                         "En Documentos, separe con | y escriba los días después de dos puntos. ",
                         "Sin número se exigen ", .SOL_VIGENCIA_DOCUMENTO,
                         " días desde la expedición; 0 acepta cualquier fecha.")
            ),
            racafeForms::racafeFormFooter(
              racafeForms::racafeButtonDownload("plantilla_masiva", "Descargar plantilla",
                                                icon = "file-excel", ns = ns)
            )
          )
        )
      ),
      column(width = 6, uiOutput(ns("resultado_masivo")))
    )
  )
}

# Contenido del archivo cargado, antes de crear las solicitudes
.sol_vista_masiva_ui <- function(lote, ns) {
  if (is.null(lote)) {
    return(p(class = "small", "Cargue el archivo para revisar su contenido."))
  }
  if (is.character(lote)) {
    return(racafeForms::racafeFormMessage(lote, type = "error", flush = TRUE))
  }
  con_error <- sum(nzchar(lote$errores))
  filas <- Map(function(fila, error, repetir) {
    documento <- paste(c(fila$numero_documento,
                         fila$digito_verificacion[nzchar(fila$digito_verificacion)]),
                       collapse = "-")
    detalle <- if (nzchar(error)) error else {
      paste0("Documentos: ", length(fila$documentos), ". Enlace: ", fila$vigencia_dias,
             if (fila$vigencia_dias == 1L) " día." else " días.",
             if (repetir) " El NIT ya tiene solicitudes; se creará otra.")
    }
    estado <- if (nzchar(error)) tags$span(class = "text-danger", "Con error") else {
      tags$span(class = "text-success", "Lista")
    }
    list(fila$nombre, paste(fila$tipo_documento, documento), fila$correo, estado, detalle)
  }, lote$filas, lote$errores, lote$datos$RepetirNIT)
  tagList(
    racafeForms::racafeFormMessage(
      sprintf("Filas: %d. Listas: %d. Con error: %d. Aún no se han creado solicitudes.",
              length(filas), length(filas) - con_error, con_error),
      type = if (con_error) "warning" else "info", flush = TRUE
    ),
    racafeForms::racafeTable(c("Tercero", "Documento", "Correo", "Estado", "Detalle"),
                             unname(filas), wrap = c(1L, 5L)),
    # Solo se puede crear con al menos una fila lista
    if (con_error < length(filas)) {
      racafeForms::racafeFormFooter(
        racafeForms::racafeButton("procesar_masivo", "Crear y enviar solicitudes",
                                  icon = "paper-plane", ns = ns)
      )
    }
  )
}

# Resumen de color y una fila por solicitud del archivo
.sol_resultado_masivo_ui <- function(resultados) {
  enviadas <- sum(vapply(resultados, function(x) x$estado == "ENVIADO", logical(1)))
  pendientes <- length(resultados) - enviadas
  filas <- lapply(resultados, function(x) {
    # Con código, la solicitud existe aunque el correo haya fallado
    estado <- if (x$estado == "ENVIADO") {
      tags$span(class = "text-success", "Enviada")
    } else {
      tags$span(class = "text-danger",
                if (nzchar(x$codigo)) "Creada sin enviar" else "No creada")
    }
    list(x$nombre, if (nzchar(x$codigo)) x$codigo else "—", estado, x$detalle)
  })
  tagList(
    racafeForms::racafeFormMessage(
      sprintf("Procesadas: %d. Enviadas: %d. Con error: %d.", length(resultados), enviadas,
              pendientes),
      type = if (!pendientes) "success" else if (enviadas) "warning" else "error", flush = TRUE
    ),
    racafeForms::racafeTable(c("Tercero", "Solicitud", "Estado", "Detalle"), filas,
                             wrap = c(1L, 4L))
  )
}

# Pestañas del módulo
SolicitudesUI <- function(id) {
  ns <- NS(id)
  bs4Dash::tabsetPanel(
    tabPanel("Creación individual", .sol_individual_ui(ns), value = "individual"),
    tabPanel("Creación masiva", .sol_masiva_ui(ns), value = "masiva"),
    id = ns("modo_solicitud"), selected = "individual", type = "tabs"
  )
}

# Todos los datos del tercero y de la solicitud creada
.sol_resumen_ui <- function(resultado) {
  datos <- resultado$datos
  documento <- datos$numero_documento
  if (identical(datos$tipo_documento, "NIT")) {
    documento <- paste0(documento, "-", racafeCore::DigitoVerificacion(documento))
  }
  estado <- switch(resultado$estado_correo, ENVIADO = c("Correo enviado", "success"),
                   ERROR = c("Error de envío", "danger"), c("Correo sin enviar", "warning"))
  racafeForms::racafeCard(
    title = NULL, variant = "muted",
    racafeForms::racafeInfoGrid(
      racafeForms::racafeInfoItem("Nombre completo o razón social", datos$nombre),
      racafeForms::racafeInfoItem("Documento", paste(datos$tipo_documento, documento)),
      racafeForms::racafeInfoItem("Correo electrónico", datos$correo),
      racafeForms::racafeInfoItem("Celular", datos$celular),
      racafeForms::racafeInfoItem("Solicitud", resultado$codigo),
      racafeForms::racafeInfoItem("Estado",
                                  racafeForms::racafeStatusBadge(estado[1L], variant = estado[2L],
                                                                 size = "xs")),
      racafeForms::racafeInfoItem("Vigencia del enlace",
                                  paste(datos$vigencia_dias,
                                        if (datos$vigencia_dias == 1L) "día" else "días")),
      racafeForms::racafeInfoItem("Vence", paste(resultado$vencimiento, "(hora de Colombia)"))
    ),
    racafeForms::racafeInfoItem(
      "Documentos solicitados",
      tags$ul(class = "mb-0 pl-3",
              lapply(.sol_nombres_documentos(datos$documentos, datos$vigencias), tags$li))
    )
  )
}

# Resumen, correo, enlace y código QR de la solicitud creada
.sol_compartir_ui <- function(resultado, ns) {
  if (is.null(resultado)) {
    return(racafeForms::racafePanel(
      "Compartir con el tercero",
      p(class = "small", "No se han creado solicitudes en esta sesión."),
      p(class = "small",
        "Cree una solicitud para generar el enlace, el código QR y la vista previa del correo.")
    ))
  }
  enviado <- identical(resultado$estado_correo, "ENVIADO")
  # Un fallo de envío deja el código técnico en un detalle plegado
  estado <- switch(
    resultado$estado_correo,
    ENVIADO = racafeForms::racafeFormMessage(resultado$detalle_correo, type = "success",
                                             flush = TRUE),
    ERROR = racafeForms::racafeFormMessage("No fue posible enviar el correo.", type = "error",
                                           details = resultado$detalle_correo, flush = TRUE),
    racafeForms::racafeFormMessage(resultado$detalle_correo, type = "warning", flush = TRUE)
  )
  # Mismo tamaño de letra que el formulario
  tags$div(
    class = "rf-form--compact",
    racafeForms::racafePanel(
      "Compartir con el tercero",
      tagAppendAttributes(.sol_resumen_ui(resultado), class = "mb-3"),
      racafeForms::racafeStack(
        racafeForms::racafeDetailSection(
          "Correo",
          estado,
          racafeForms::racafeActionBar(
            left = tags$span(class = "small", if (enviado) "Enviado a" else "Se enviará a",
                             resultado$correo_destino),
            right = tagList(
              racafeForms::racafeButton("ver_correo", "Previsualizar correo", icon = "envelope",
                                        variant = "secondary", ns = ns),
              if (!enviado) racafeForms::racafeButton("enviar_correo", "Enviar correo",
                                                      icon = "paper-plane", ns = ns)
            )
          )
        ),
        # El título de la sección ya nombra el campo
        racafeForms::racafeDetailSection(
          "Enlace",
          racafeForms::racafeInputReadOnly("enlace_solicitud", "Enlace", value = resultado$enlace,
                                           copyable = TRUE, notify = "Enlace copiado",
                                           label_hidden = TRUE, ns = ns)
        ),
        racafeForms::racafeDetailSection(
          "Código QR",
          racafeForms::racafeActionBar(
            left = tags$img(src = resultado$qr, alt = paste("QR", resultado$codigo), width = "180",
                            height = "180"),
            right = tagList(
              racafeForms::racafeCopyButton("copiar_qr", "Copiar QR", image = resultado$qr,
                                            notify = "Código QR copiado", ns = ns),
              racafeForms::racafeButton("ampliar_qr", "Ampliar QR", icon = "expand",
                                        variant = "secondary", ns = ns)
            )
          )
        )
      )
    ),
    # Fuera del panel: inicia otra solicitud, no actúa sobre la actual
    racafeForms::racafeActionBar(
      right = racafeForms::racafeButton("nueva_solicitud", "Nueva solicitud", icon = "plus",
                                        variant = "secondary", ns = ns)
    )
  )
}

## Server ----
# Creación individual y masiva, y comunicación con el tercero
SolicitudesServer <- function(id, usuario, recarga) {
  moduleServer(id, function(input, output, session) {
    # Estado del módulo
    requisitos <- reactiveVal(ListarRequisitosDisponibles())
    solicitud_activa <- reactiveVal(NULL)
    lote_masivo <- reactiveVal(NULL)
    resultado_masivo <- reactiveVal(NULL)
    loader_correo <- racafeShiny::racafeLoader(session, type = "enviar", text = "Enviando correo…")

    # Al digitar señala los datos no válidos; al crear, también los obligatorios vacíos
    validacion <- racafeForms::racafeFormValidation(input, form = .sol_individual_ui(session$ns),
                                                    session = session, rules = .SOL_REGLAS,
                                                    live = TRUE)

    # El ejemplo del número corresponde al tipo de documento elegido
    observeEvent(input$tipo_documento, {
      updateTextInput(session, "numero_documento",
                      placeholder = .SOL_EJEMPLOS_DOCUMENTO[[input$tipo_documento]])
    }, ignoreInit = TRUE)

    # Registra como envío la copia del enlace o del código QR
    registrar_copia <- function(resultado_copia, tipo) {
      if (!isTRUE(resultado_copia$success) || is.null(solicitud_activa())) return(invisible(NULL))
      tryCatch({
        resultado <- .sol_registrar_comparticion(solicitud_activa(), usuario(), tipo)
        solicitud_activa(resultado)
        recarga(recarga() + 1L)
      }, error = function(e) {
        racafeForms::racafeNotify(session, "Copia realizada sin registro", conditionMessage(e),
                                  type = "warning")
      })
      invisible(NULL)
    }

    # Mantiene los requisitos al día sin perder lo elegido; solo redibuja si cambian
    observeEvent(recarga(), requisitos(ListarRequisitosDisponibles()))
    output$documentos <- renderUI({
      disponibles <- requisitos()
      isolate(.sol_documentos_ui(disponibles, input, session$ns))
    })

    # Con una solicitud activa hay que pulsar Nueva solicitud antes de crear otra
    observe(racafeForms::racafeToggle("crear_solicitud", is.null(solicitud_activa())))

    # Panel de la solicitud activa
    output$compartir_individual <- renderUI(.sol_compartir_ui(solicitud_activa(), session$ns))

    # Copia del código QR y del enlace
    observeEvent(input$copiar_qr_copy_result, {
      registrar_copia(input$copiar_qr_copy_result, "qr")
    }, ignoreInit = TRUE)

    observeEvent(input$copiar_qr_modal_copy_result, {
      registrar_copia(input$copiar_qr_modal_copy_result, "qr")
    }, ignoreInit = TRUE)

    observeEvent(input$enlace_solicitud_copy_copy_result, {
      registrar_copia(input$enlace_solicitud_copy_copy_result, "enlace")
    }, ignoreInit = TRUE)

    # Limpieza del formulario para otra solicitud
    observeEvent(input$nueva_solicitud, {
      racafeForms::racafeResetForm(session, "solicitud_individual", clear = FALSE)
      racafeForms::racafeResetValidation(validacion)
      solicitud_activa(NULL)
      racafeForms::racafeNotify(session, "Formulario limpio", "Puede crear una nueva solicitud.",
                                type = "success")
    })

    # Creación confirmada de la solicitud individual
    crear <- racafeForms::racafeConfirmAction("confirmar_creacion", function(datos) {
      solicitud_activa(.sol_crear(datos, usuario()))
      recarga(recarga() + 1L)
      racafeForms::racafeNotify(
        session, "Solicitud registrada",
        "La solicitud fue creada correctamente y está disponible para ser enviada al tercero.",
        type = "success"
      )
    }, "No fue posible crear la solicitud", session)

    # Validación y confirmación previas
    observeEvent(input$crear_solicitud, {
      if (!validacion$validate()) return(invisible(NULL))
      datos <- .sol_datos_individuales(input)
      cond <- .sol_validar(datos)
      if (any(cond)) return(.sol_mostrar_errores(cond))
      # Un NIT con solicitudes exige una confirmación con advertencia
      existentes <- .sol_solicitudes_nit(datos)
      datos$repetir_nit <- !is.null(existentes)
      if (datos$repetir_nit) {
        crear(datos, "El NIT ya tiene solicitudes", .sol_aviso_nit(datos, existentes),
              confirm_label = "Crear otra")
      } else {
        crear(datos, "Crear solicitud", paste("Se creará la solicitud para", datos$nombre),
              confirm_label = "Crear")
      }
    })

    # Envío confirmado del correo
    enviar <- racafeForms::racafeConfirmAction("confirmar_envio", function(solicitud) {
      loader_correo$show()
      on.exit(loader_correo$hide())
      resultado <- .sol_enviar(solicitud, usuario())
      solicitud_activa(resultado)
      recarga(recarga() + 1L)
      tipo <- if (identical(resultado$estado_correo, "ENVIADO")) "success" else "warning"
      racafeForms::racafeNotify(session, "Resultado del envío", resultado$detalle_correo,
                                type = tipo)
    }, "No fue posible enviar el correo", session)

    observeEvent(input$enviar_correo, {
      resultado <- solicitud_activa()
      req(resultado)
      enviar(resultado, "Enviar correo", paste("Se enviará el correo a", resultado$correo_destino),
             confirm_label = "Enviar")
    })

    # Código QR ampliado
    observeEvent(input$ampliar_qr, {
      resultado <- solicitud_activa()
      req(resultado)
      showModal(racafeForms::racafeModal(
        tags$div(align = "center", tags$img(src = resultado$qr, alt = paste("QR", resultado$codigo),
                                           width = "500", height = "500")),
        title = paste("Código QR", resultado$codigo), size = "subventana3",
        footer = racafeForms::racafeModalFooter(
          modalButton("Cerrar"),
          racafeForms::racafeCopyButton("copiar_qr_modal", "Copiar QR", image = resultado$qr,
                                        notify = "Código QR copiado", ns = session$ns)
        )
      ))
    })

    # Vista previa aislada del correo
    observeEvent(input$ver_correo, {
      resultado <- solicitud_activa()
      req(resultado)
      showModal(racafeForms::racafeModal(
        tags$iframe(srcdoc = resultado$correo$html, title = "Vista previa del correo",
                    width = "100%", height = "600", sandbox = ""),
        title = resultado$correo$asunto, size = "ventana"
      ))
    })

    # Plantilla de Excel para la carga masiva
    output$plantilla_masiva <- downloadHandler(
      filename = function() "plantilla_solicitudes_masivas.xlsx",
      content = function(file) {
        plantilla <- data.frame(
          Nombre = "Empresa Ejemplo SAS", TipoDocumento = "NIT", NumeroDocumento = "900123456",
          Correo = "correo@empresa.com", Celular = "3001234567",
          Documentos = "RUT:30|CERL:60|HABEAS", VigenciaDias = 7
        )
        openxlsx::write.xlsx(plantilla, file, overwrite = TRUE)
      }
    )

    # Procesa cada fila por separado; un error no detiene el lote
    crear_lote <- racafeForms::racafeConfirmAction("confirmar_masivo", function(datos) {
      loader_correo$show()
      on.exit(loader_correo$hide())
      resultados <- lapply(seq_len(nrow(datos)), function(i) {
        fila <- .sol_fila_masiva(datos, i)
        cond <- .sol_validar(fila)
        if (any(cond)) {
          return(list(nombre = fila$nombre, codigo = "", estado = "ERROR",
                      detalle = paste(names(cond)[cond], collapse = "; ")))
        }
        codigo <- ""
        tryCatch({
          creada <- .sol_crear(fila, usuario())
          codigo <- creada$codigo
          resultado <- .sol_enviar(creada, usuario())
          list(nombre = fila$nombre, codigo = codigo, estado = resultado$estado_correo,
               detalle = resultado$detalle_correo)
        }, error = function(e) {
          list(nombre = fila$nombre, codigo = codigo, estado = "ERROR",
               detalle = conditionMessage(e))
        })
      })
      resultado_masivo(resultados)
      recarga(recarga() + 1L)
    }, "No fue posible procesar el archivo", session)

    # Vista previa al cargar el archivo; un error de lectura se muestra en el panel
    observeEvent(input$archivo_masivo, {
      resultado_masivo(NULL)
      lote_masivo(tryCatch(.sol_marcar_nit_repetidos(.sol_leer_masivas(input$archivo_masivo)),
                           error = conditionMessage))
    })

    # Nueva lectura del archivo, por si cambiaron las solicitudes, y confirmación del lote
    observeEvent(input$procesar_masivo, {
      tryCatch({
        lote <- .sol_marcar_nit_repetidos(.sol_leer_masivas(input$archivo_masivo))
        aviso <- if (length(lote$repetidos)) {
          paste0(" Estos NIT ya tienen solicitudes y recibirán otra: ",
                 paste(lote$repetidos, collapse = ", "),
                 ". Su correo registrado será el del archivo.")
        }
        con_error <- sum(nzchar(lote$errores))
        if (con_error) {
          aviso <- paste0(" Filas con error que no se crearán: ", con_error, ".", aviso)
        }
        crear_lote(lote$datos, "Crear solicitudes masivas",
                   paste0("Solicitudes que se crearán y enviarán: ", nrow(lote$datos) - con_error,
                          ".", aviso),
                   confirm_label = "Crear y enviar")
      }, error = function(e) {
        racafeForms::racafeNotify(session, "No fue posible leer el archivo", conditionMessage(e),
                                  type = "error")
      })
    })

    # Vista previa del archivo y, después de procesarlo, resultado por fila. El resultado no
    # incluye el botón de crear: repetir el lote exige cargar el archivo de nuevo
    output$resultado_masivo <- renderUI({
      if (is.null(resultado_masivo())) {
        racafeForms::racafePanel("Vista previa del archivo",
                                 .sol_vista_masiva_ui(lote_masivo(), session$ns))
      } else {
        racafeForms::racafePanel("Resultado del envío",
                                 .sol_resultado_masivo_ui(resultado_masivo()))
      }
    })
  })
}
