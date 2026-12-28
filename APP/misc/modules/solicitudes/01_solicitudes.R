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
            tagAppendAttributes(
              racafeForms::racafeFormGroup(title = "Documentos a incluir",
                                           uiOutput(ns("documentos"))),
              class = "mt-3"
            ),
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
      column(width = 6,
             racafeForms::racafePanel("Compartir con el tercero",
                                      uiOutput(ns("compartir_individual"))))
    )
  )
}

# Tabla con el mismo estilo de Documentos a incluir: borde solo en el encabezado
# largas: columnas que pueden ocupar varias líneas; las demás no se parten
.sol_tabla_ui <- function(encabezados, filas, largas) {
  larga <- seq_along(encabezados) %in% largas
  tags$div(class = "rf-form--compact", tags$div(class = "rf-summary-table", tags$table(
    class = "rf-table",
    tags$thead(tags$tr(lapply(encabezados, function(x) {
      tags$th(scope = "col", class = "text-nowrap", x)
    }))),
    tags$tbody(lapply(filas, function(fila) {
      tags$tr(Map(function(celda, es_larga) {
        # El ancho mínimo evita partir palabras en celular; la tabla se desplaza
        tags$td(class = paste("align-middle border-0 py-2", if (!es_larga) "text-nowrap"),
                style = if (es_larga) "min-width: 9rem;", celda)
      }, fila, larga))
    }))
  )))
}

# Carga masiva desde Excel
.sol_masiva_ui <- function(ns) {
  columnas <- list(
    list("1", "Nombre", "Nombre completo o razón social", "Empresa Ejemplo SAS"),
    list("2", "TipoDocumento", paste(.SOL_TIPOS_DOCUMENTO, collapse = ", "), "NIT"),
    list("3", "NumeroDocumento", "Número del tercero", .SOL_EJEMPLOS_DOCUMENTO[["NIT"]]),
    list("4", "Correo", "Recibe la invitación y el código", "nombre@empresa.com"),
    list("5", "Celular", "Opcional", "3001234567"),
    list("6", "Documentos", "Documentos y vigencia en días. Vacío: todos",
         "RUT:30|CERL:60|HABEAS"),
    list("7", "VigenciaDias", paste0("Días del enlace. Vacío: ", DOCUMENTOS_VIGENCIA_DIAS), "7")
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
            tagAppendAttributes(
              racafeForms::racafeFormGroup(
                title = "Columnas del archivo",
                .sol_tabla_ui(c("#", "Columna", "Contenido", "Ejemplo"), columnas,
                              largas = 3L),
                tags$small(class = "rf-help d-block mt-2 mb-3",
                           "En Documentos, separe con | y escriba los días después de dos puntos. ",
                           "Sin número se exigen ", .SOL_VIGENCIA_DOCUMENTO,
                           " días desde la expedición; 0 acepta cualquier fecha.")
              ),
              class = "mt-3"
            ),
            racafeForms::racafeFormFooter(
              racafeForms::racafeButtonDownload("plantilla_masiva", "Descargar plantilla",
                                                icon = "file-excel", ns = ns),
              racafeForms::racafeButton("procesar_masivo", "Crear y enviar solicitudes",
                                        icon = "paper-plane", ns = ns)
            )
          )
        )
      ),
      column(width = 6,
             racafeForms::racafePanel("Resultado del envío", uiOutput(ns("resultado_masivo"))))
    )
  )
}

# Resumen de color y una fila por solicitud del archivo
.sol_resultado_masivo_ui <- function(resultados) {
  if (is.null(resultados)) {
    return(p(class = "small", "Cargue el archivo para crear y enviar las solicitudes."))
  }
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
    list(x$fila, x$nombre, if (nzchar(x$codigo)) x$codigo else "—", estado, x$detalle)
  })
  tagList(
    tagAppendAttributes(
      racafeForms::racafeFormMessage(
        sprintf("Procesadas: %d. Enviadas: %d. Con error: %d.", length(resultados), enviadas,
                pendientes),
        type = if (!pendientes) "success" else if (enviadas) "warning" else "error"
      ),
      class = "px-0"
    ),
    .sol_tabla_ui(c("#", "Tercero", "Solicitud", "Estado", "Detalle"), filas, largas = c(2L, 5L))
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

# Enlace, código QR y correo de la solicitud creada
.sol_compartir_ui <- function(resultado, ns) {
  if (is.null(resultado)) {
    return(tagList(
      p(class = "small", "No se han creado solicitudes en esta sesión."),
      p(class = "small",
        "Cree una solicitud para generar el enlace, el código QR y la vista previa del correo.")
    ))
  }
  enviado <- identical(resultado$estado_correo, "ENVIADO")
  enlace <- racafeForms::racafeInputReadOnly("enlace_solicitud", "Enlace", value = resultado$enlace,
                                             copyable = TRUE, ns = ns, notify = FALSE)
  # El título de la sección ya nombra el campo; la etiqueta queda para lectores de pantalla
  enlace <- htmltools::tagQuery(enlace)$
    find(".control-label")$addClass("sr-only")$resetSelected()$
    find(".rf-readonly-label")$remove()$allTags()
  # Un fallo de envío deja el código técnico en un detalle plegado
  estado <- switch(
    resultado$estado_correo,
    ENVIADO = racafeForms::racafeFormMessage(resultado$detalle_correo, type = "success"),
    ERROR = racafeForms::racafeFormMessage("No fue posible enviar el correo.", type = "error",
                                           details = resultado$detalle_correo),
    racafeForms::racafeFormMessage(resultado$detalle_correo, type = "warning")
  )
  # Mismo tamaño de letra que el formulario
  tags$div(class = "rf-form--compact", racafeForms::racafeStack(
    racafeForms::racafeActionBar(
      left = tagList(tags$strong(class = "small font-weight-bold", resultado$codigo),
                     tags$span(class = "small", "Vence", resultado$vencimiento,
                               "(hora de Colombia)")),
      right = racafeForms::racafeButton("nueva_solicitud", "Nueva solicitud", icon = "plus",
                                        variant = "secondary", ns = ns)
    ),
    racafeForms::racafeDetailSection(
      "Correo",
      tagAppendAttributes(estado, class = "px-0"),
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
    racafeForms::racafeDetailSection("Enlace", enlace),
    racafeForms::racafeDetailSection(
      "Código QR",
      racafeForms::racafeActionBar(
        left = tags$img(src = resultado$qr, alt = paste("QR", resultado$codigo), width = "180",
                        height = "180"),
        right = tagList(
          racafeForms::racafeCopyButton("copiar_qr", "Copiar QR", image = resultado$qr,
                                        notify = FALSE, ns = ns),
          racafeForms::racafeButton("ampliar_qr", "Ampliar QR", icon = "expand",
                                    variant = "secondary", ns = ns)
        )
      )
    )
  ))
}

## Server ----
# Creación individual y masiva, y comunicación con el tercero
SolicitudesServer <- function(id, usuario, recarga) {
  moduleServer(id, function(input, output, session) {
    # Estado del módulo
    requisitos <- reactiveVal(ListarRequisitosDisponibles())
    pendiente_individual <- reactiveVal(NULL)
    solicitud_activa <- reactiveVal(NULL)
    pendiente_masivo <- reactiveVal(NULL)
    resultado_masivo <- reactiveVal(NULL)
    enviando_correo <- reactiveVal(FALSE)
    loader_correo <- racafeShiny::racafeLoader(session, type = "enviar", text = "Enviando correo…")

    # Al crear, muestra debajo de cada campo todos los errores, incluidos los obligatorios
    formulario <- .sol_individual_ui(session$ns)
    reglas <- list(
      numero_documento = function(valor, valores) {
        .sol_valida_documento(.sol_texto(valores$tipo_documento), valor)
      },
      correo = function(valor, valores) .sol_valida_correo(valor),
      celular = function(valor, valores) .sol_valida_celular(valor)
    )
    validacion <- racafeForms::racafeFormValidation(input, form = formulario, session = session,
                                                    rules = reglas)

    # Mientras se digita, solo muestra errores de campos con contenido. Prioridad menor: debe
    # ejecutarse después del validador, que limpia los mensajes antes del primer intento
    observe({
      if (validacion$attempted()) return(invisible(NULL))
      resultado <- racafeForms::racafeValidateForm(input, formulario, rules = reglas)
      con_texto <- vapply(resultado$values[resultado$pending],
                          function(valor) nzchar(.sol_texto(valor)), logical(1))
      resultado$pending <- resultado$pending[con_texto]
      racafeForms::racafeShowValidation(session, resultado, focus = FALSE)
    }, priority = -1)

    # El ejemplo del número corresponde al tipo de documento elegido
    observeEvent(input$tipo_documento, {
      updateTextInput(session, "numero_documento",
                      placeholder = .SOL_EJEMPLOS_DOCUMENTO[[input$tipo_documento]])
    }, ignoreInit = TRUE)

    # Registra como envío la copia del enlace o del código QR
    registrar_copia <- function(resultado_copia, tipo) {
      .sol_notificar_copia(session, resultado_copia, tipo)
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
      pendiente_individual(NULL)
      solicitud_activa(NULL)
      racafeForms::racafeNotify(session, "Formulario limpio", "Puede crear una nueva solicitud.",
                                type = "success")
    })

    # Validación y confirmación de la solicitud individual
    observeEvent(input$crear_solicitud, {
      if (!validacion$validate()) return(invisible(NULL))
      datos <- .sol_datos_individuales(input)
      cond <- .sol_validar(datos)
      if (any(cond)) return(.sol_mostrar_errores(cond))
      # Un NIT con solicitudes exige una confirmación con advertencia
      existentes <- .sol_solicitudes_nit(datos)
      datos$repetir_nit <- !is.null(existentes)
      pendiente_individual(datos)
      racafeForms::racafeConfirm(
        session, "confirmar_creacion",
        if (datos$repetir_nit) "El NIT ya tiene solicitudes" else "Crear solicitud",
        if (datos$repetir_nit) .sol_aviso_nit(datos, existentes)
        else paste("Se creará la solicitud para", datos$nombre),
        confirm_label = if (datos$repetir_nit) "Crear otra" else "Crear", ns = session$ns
      )
    })

    # Creación confirmada
    observeEvent(input$confirmar_creacion, {
      if (!isTRUE(input$confirmar_creacion) || is.null(pendiente_individual())) {
        return(invisible(NULL))
      }
      datos <- pendiente_individual()
      pendiente_individual(NULL)
      tryCatch({
        solicitud_activa(.sol_crear(datos, usuario()))
        recarga(recarga() + 1L)
        racafeForms::racafeNotify(
          session, "Solicitud registrada",
          "La solicitud fue creada correctamente y está disponible para ser enviada al tercero.",
          type = "success"
        )
      }, error = function(e) {
        racafeForms::racafeNotify(session, "No fue posible crear la solicitud", conditionMessage(e),
                                  type = "error")
      })
    }, ignoreInit = TRUE)

    # Confirmación previa al envío del correo
    observeEvent(input$enviar_correo, {
      resultado <- solicitud_activa()
      req(resultado)
      racafeForms::racafeConfirm(session, "confirmar_envio", "Enviar correo",
                                 paste("Se enviará el correo a", resultado$correo_destino),
                                 confirm_label = "Enviar", ns = session$ns)
    })

    # Envío confirmado, protegido contra doble clic
    observeEvent(input$confirmar_envio, {
      if (!isTRUE(input$confirmar_envio) || is.null(solicitud_activa()) || enviando_correo()) {
        return(invisible(NULL))
      }
      enviando_correo(TRUE)
      loader_correo$show()
      tryCatch({
        resultado <- .sol_enviar(solicitud_activa(), usuario())
        solicitud_activa(resultado)
        recarga(recarga() + 1L)
        tipo <- if (identical(resultado$estado_correo, "ENVIADO")) "success" else "warning"
        racafeForms::racafeNotify(session, "Resultado del envío", resultado$detalle_correo,
                                  type = tipo)
      }, error = function(e) {
        racafeForms::racafeNotify(session, "No fue posible enviar el correo", conditionMessage(e),
                                  type = "error")
      }, finally = {
        enviando_correo(FALSE)
        loader_correo$hide()
      })
    }, ignoreInit = TRUE)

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
                                        notify = FALSE, ns = session$ns)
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

    # Lectura del archivo y confirmación del lote
    observeEvent(input$procesar_masivo, {
      tryCatch({
        lote <- .sol_marcar_nit_repetidos(.sol_leer_masivas(input$archivo_masivo))
        pendiente_masivo(lote$datos)
        aviso <- if (length(lote$repetidos)) {
          paste0(" Estos NIT ya tienen solicitudes y recibirán otra: ",
                 paste(lote$repetidos, collapse = ", "),
                 ". Su correo registrado será el del archivo.")
        }
        racafeForms::racafeConfirm(
          session, "confirmar_masivo", "Crear solicitudes masivas",
          paste0("Se crearán y enviarán ", nrow(lote$datos), " solicitudes.", aviso),
          confirm_label = "Crear y enviar", ns = session$ns
        )
      }, error = function(e) {
        racafeForms::racafeNotify(session, "No fue posible leer el archivo", conditionMessage(e),
                                  type = "error")
      })
    })

    # Procesa cada fila por separado; un error no detiene el lote
    observeEvent(input$confirmar_masivo, {
      if (!isTRUE(input$confirmar_masivo) || is.null(pendiente_masivo())) return(invisible(NULL))
      datos <- pendiente_masivo()
      pendiente_masivo(NULL)
      resultados <- lapply(seq_len(nrow(datos)), function(i) {
        fila <- .sol_fila_masiva(datos, i)
        cond <- .sol_validar(fila)
        if (any(cond)) {
          return(list(fila = i, nombre = fila$nombre, codigo = "", estado = "ERROR",
                      detalle = paste(names(cond)[cond], collapse = "; ")))
        }
        codigo <- ""
        tryCatch({
          creada <- .sol_crear(fila, usuario())
          codigo <- creada$codigo
          resultado <- .sol_enviar(creada, usuario())
          list(fila = i, nombre = fila$nombre, codigo = codigo, estado = resultado$estado_correo,
               detalle = resultado$detalle_correo)
        }, error = function(e) {
          list(fila = i, nombre = fila$nombre, codigo = codigo, estado = "ERROR",
               detalle = conditionMessage(e))
        })
      })
      resultado_masivo(resultados)
      recarga(recarga() + 1L)
    }, ignoreInit = TRUE)

    # Resumen del lote y detalle por fila
    output$resultado_masivo <- renderUI(.sol_resultado_masivo_ui(resultado_masivo()))
  })
}
