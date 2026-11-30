# Módulo de administración de formularios PDF ----
.formularios_opciones <- function() {
  catalogo <- ListarCatalogoFormularios()
  stats::setNames(names(catalogo), vapply(catalogo, `[[`, character(1), "nombre"))
}

.formularios_mapeo_vacio <- function() .FOR_CAMPOS_FT_GN_05[0, , drop = FALSE]

.formularios_mapeo_detectado <- function(resultado) {
  origen <- if (length(resultado$campos_pdf)) resultado$campos_pdf else resultado$campos_sugeridos
  if (!length(origen)) return(.formularios_mapeo_vacio())
  dplyr::bind_rows(lapply(seq_along(origen), function(i) {
    campo <- origen[[i]]
    nombre <- campo$nombre_pdf %||% campo$campo_pdf %||% campo$codigo %||% paste0("CAMPO_", i)
    tipo_pdf <- toupper(campo$tipo_pdf %||% campo$tipo %||% "TEXTO")
    tipo <- if (tipo_pdf %in% c("/BTN", "CASILLA")) "CASILLA" else "TEXTO"
    tibble::tibble(
      Orden = i, CodigoCampo = toupper(gsub("[^A-Za-z0-9]+", "_", nombre)),
      Etiqueta = campo$etiqueta %||% nombre, Tipo = tipo, Obligatorio = FALSE,
      CampoPdf = nombre, CampoSi = "", CampoNo = ""
    )
  }))
}

.formularios_modificaciones <- function(cambios, vacio) {
  if (!length(cambios)) return(vacio)
  dplyr::bind_rows(lapply(cambios, function(x) {
    tibble::tibble(
      Id = x$id, Pagina = as.integer(x$pagina), TextoOriginal = x$texto_original,
      Nuevo = x$nuevo, x = x$x, y = x$y, ancho = x$ancho, alto = x$alto, tamano = x$tamano
    )
  }))
}

.formularios_contenido_ui <- function(ns) {
  tagList(
    tags$div(class = "documentos-cajas-row"),
    fluidRow(
      column(
        width = 5,
        racafePanel(
          "Plantilla PDF",
          racafeForm(
            id = "formulario_pdf", ns = ns, variant = "plain",
            racafeInputSelect("formulario", "Formulario", choices = .formularios_opciones(),
                              selected = "FORM_HABEAS", empty = FALSE, ns = ns),
            racafeActionBar(
              left = racafeButton("cargar_formulario", "Cargar", icon = "folder-open",
                                  variant = "secondary", ns = ns),
              right = racafeButton("nuevo_formulario", "Nuevo", icon = "plus",
                                   variant = "secondary", ns = ns)
            ),
            racafeFormRow(
              columns = 2, responsive = "auto",
              racafeInputText("codigo", "Código interno", value = "FORM_HABEAS", required = TRUE, ns = ns),
              racafeInputText("codigo_documento", "Código documental", value = "FT-GN-05",
                              required = TRUE, ns = ns)
            ),
            racafeInputText("nombre", "Nombre del formato", required = TRUE, ns = ns),
            racafeFormRow(
              columns = 2, responsive = "auto",
              racafeInputNumeric("version", "Versión", value = 7, min = 1, format = "integer", ns = ns),
              racafeInputText("fecha_formato", "Fecha del formato", value = "2025-01-28",
                              help = "Formato AAAA-MM-DD.", required = TRUE, ns = ns)
            ),
            racafeInputFile("archivo_pdf", "PDF del formato", accept = ".pdf",
                            max_size = .FOR_MAX_PDF, ns = ns),
            racafeActionBar(
              left = racafeButton("analizar_pdf", "Analizar y preparar AcroForm", icon = "magnifying-glass",
                                  variant = "secondary", ns = ns),
              right = NULL
            ),
            uiOutput(ns("resumen_analisis")),
            racafeInputSwitch("activo", "Disponible para diligenciamiento", value = TRUE, ns = ns),
            racafeActionBar(
              left = racafeButtonDownload("descargar_pdf", "Descargar PDF vigente",
                                          icon = "file-pdf", ns = ns),
              right = NULL
            ),
            racafeFormFooter(racafeButtonSave("guardar_formulario", "Guardar versión", ns = ns))
          )
        )
      ),
      column(
        width = 7,
        racafePanel(
          "Análisis y configuración",
          p("El PDF original se conserva sin cambios. La plantilla editable se genera como una copia versionada."),
          TablaVancouverUI(ns("tabla_detectados"), descargable = FALSE),
          hr(),
          racafeInputSelect("texto_detectado", "Texto del PDF", choices = character(),
                            selected = NULL, empty = TRUE, ns = ns),
          racafeInputTextArea("texto_nuevo", "Texto de reemplazo", rows = 3, ns = ns),
          racafeActionBar(
            left = racafeButton("agregar_texto", "Agregar modificación", icon = "pen",
                                variant = "secondary", ns = ns),
            right = racafeButtonDelete("eliminar_texto", "Eliminar modificación", ns = ns)
          ),
          TablaVancouverUI(ns("tabla_textos"), descargable = FALSE),
          hr(),
          p("El mapeo define cómo se presentan y diligencian los campos detectados en el portal."),
          racafeInputFile("archivo_mapeo", "Modificar mapeo desde Excel", accept = ".xlsx",
                          max_size = 5 * 1024^2, ns = ns),
          racafeActionBar(
            left = racafeButtonDownload("plantilla_mapeo", "Descargar mapeo", icon = "file-excel", ns = ns),
            right = racafeButton("aplicar_mapeo", "Aplicar mapeo", icon = "upload",
                                 variant = "secondary", ns = ns)
          ),
          TablaVancouverUI(ns("tabla_campos"), descargable = TRUE)
        )
      )
    )
  )
}

FormulariosUI <- function(id) {
  ns <- NS(id)
  uiOutput(ns("contenido"))
}

FormulariosServer <- function(id, usuario, grupo, recarga) {
  moduleServer(id, function(input, output, session) {
    campos <- reactiveVal(.FOR_CAMPOS_FT_GN_05)
    analisis <- reactiveVal(NULL)
    modificaciones <- reactiveVal(tibble::tibble(
      Id = character(), Pagina = integer(), TextoOriginal = character(), Nuevo = character(),
      x = numeric(), y = numeric(), ancho = numeric(), alto = numeric(), tamano = numeric()
    ))
    pendiente <- reactiveVal(NULL)
    autorizado <- reactive(
      any(toupper(grupo()) %in% c("ANALÍTICA", "ANALITICA")) ||
        identical(toupper(usuario()), "PAPUENTES")
    )

    output$contenido <- renderUI({
      if (!autorizado()) {
        return(racafePanel(
          "Acceso restringido",
          p("La administración está disponible para el grupo ANALÍTICA y el usuario PAPUENTES.")
        ))
      }
      .formularios_contenido_ui(session$ns)
    })

    cargar_formulario <- function(codigo) {
      formulario <- ObtenerFormularioCatalogo(codigo)
      updateTextInput(session, "codigo", value = formulario$codigo)
      updateTextInput(session, "codigo_documento", value = formulario$codigo_documento)
      updateTextInput(session, "nombre", value = formulario$nombre)
      racafeUpdateNumeric(session, "version", value = formulario$version)
      updateTextInput(session, "fecha_formato", value = format(as.Date(formulario$fecha_formato), "%Y-%m-%d"))
      racafeUpdateSwitch(session, "activo", formulario$activo)
      campos(formulario$campos %||% .for_campos_desde_finalidades(formulario$finalidades))
      analisis(formulario$analisis %||% NULL)
      cambios <- formulario$modificaciones_texto %||% list()
      modificaciones(.formularios_modificaciones(cambios, modificaciones()[0, ]))
      if (!is.null(analisis())) .actualizar_textos(analisis())
      invisible(formulario)
    }

    observeEvent(input$cargar_formulario, {
      tryCatch(cargar_formulario(input$formulario), error = function(e) {
        racafeNotify(session, "No fue posible cargar el formulario", conditionMessage(e), type = "error")
      })
    })

    observeEvent(input$nuevo_formulario, {
      updateTextInput(session, "codigo", value = "FORM_")
      updateTextInput(session, "codigo_documento", value = "")
      updateTextInput(session, "nombre", value = "")
      racafeUpdateNumeric(session, "version", value = 1)
      updateTextInput(session, "fecha_formato", value = format(Sys.Date(), "%Y-%m-%d"))
      racafeUpdateSwitch(session, "activo", TRUE)
      campos(.formularios_mapeo_vacio())
      analisis(NULL)
      modificaciones(modificaciones()[0, ])
    })

    .actualizar_textos <- function(resultado) {
      textos <- resultado$textos %||% list()
      opciones <- if (length(textos)) {
        etiquetas <- vapply(textos, function(x) {
          texto <- substr(x$texto %||% "", 1L, 90L)
          paste0("P", x$pagina, " · ", texto)
        }, character(1))
        stats::setNames(vapply(textos, `[[`, character(1), "id"), etiquetas)
      } else character()
      racafeUpdateSelect(session, "texto_detectado", choices = opciones,
                         selected = if (length(opciones)) unname(opciones[[1L]]) else NULL)
    }

    observeEvent(input$analizar_pdf, {
      tryCatch({
        resultado <- AnalizarFormularioPDF(input$archivo_pdf)
        analisis(resultado)
        modificaciones(modificaciones()[0, ])
        if (!nrow(campos())) campos(.formularios_mapeo_detectado(resultado))
        .actualizar_textos(resultado)
        racafeNotify(
          session, "PDF analizado",
          paste(length(resultado$campos_pdf), "campos existentes y",
                length(resultado$campos_sugeridos), "campos sugeridos."),
          type = "success"
        )
      }, error = function(e) {
        racafeNotify(session, "No fue posible analizar el PDF", conditionMessage(e), type = "error")
      })
    })

    output$resumen_analisis <- renderUI({
      resultado <- analisis()
      if (is.null(resultado)) return(p("Seleccione un PDF y ejecute el análisis.", class = "text-muted"))
      tipo <- if (isTRUE(resultado$acroform)) "AcroForm detectado" else "PDF plano; se generará un AcroForm"
      p(paste(resultado$paginas, "páginas ·", tipo, "· SHA-256", substr(resultado$sha256, 1L, 12L)))
    })

    campos_detectados <- reactive({
      resultado <- analisis()
      vacio <- tibble::tibble(orden = integer(), nombre_pdf = character(), tipo_pdf = character(),
                              pagina = integer(), rect = character())
      if (is.null(resultado)) return(vacio)
      campos <- if (length(resultado$campos_pdf)) resultado$campos_pdf else resultado$campos_sugeridos
      if (!length(campos)) return(vacio)
      datos <- dplyr::bind_rows(campos)
      if ("rect" %in% names(datos)) {
        datos$rect <- vapply(datos$rect, paste, FUN.VALUE = character(1), collapse = ", ")
      }
      datos
    })

    TablaVancouver(
      "tabla_detectados", data = campos_detectados, page_size = 8,
      nombre_archivo = "campos_detectados",
      col_labels = c(nombre_pdf = "Campo PDF", tipo_pdf = "Tipo", pagina = "Página"),
      footer = reactive(paste(nrow(campos_detectados()), "campos detectados"))
    )

    observeEvent(input$agregar_texto, {
      resultado <- analisis()
      texto_id <- input$texto_detectado %||% ""
      nuevo <- trimws(input$texto_nuevo %||% "")
      if (is.null(resultado) || !nzchar(texto_id) || !nzchar(nuevo)) {
        racafeNotify(session, "Modificación incompleta", "Seleccione un texto y escriba su reemplazo.",
                     type = "warning")
        return(invisible(NULL))
      }
      fragmento <- resultado$textos[vapply(resultado$textos, function(x) identical(x$id, texto_id), logical(1))]
      if (length(fragmento) != 1L) return(invisible(NULL))
      fragmento <- fragmento[[1L]]
      fila <- tibble::tibble(
        Id = fragmento$id, Pagina = as.integer(fragmento$pagina),
        TextoOriginal = fragmento$texto, Nuevo = nuevo, x = fragmento$x, y = fragmento$y,
        ancho = fragmento$ancho, alto = fragmento$alto, tamano = fragmento$tamano
      )
      actual <- modificaciones()
      modificaciones(dplyr::bind_rows(actual[actual$Id != texto_id, , drop = FALSE], fila))
      updateTextAreaInput(session, "texto_nuevo", value = "")
    })

    observeEvent(input$eliminar_texto, {
      texto_id <- input$texto_detectado %||% ""
      actual <- modificaciones()
      modificaciones(actual[actual$Id != texto_id, , drop = FALSE])
    })

    TablaVancouver(
      "tabla_textos", data = reactive(dplyr::select(
        modificaciones(), Pagina, TextoOriginal, Nuevo
      )), page_size = 6, nombre_archivo = "modificaciones_texto",
      footer = reactive(paste(nrow(modificaciones()), "modificaciones"))
    )

    observeEvent(input$aplicar_mapeo, {
      tryCatch({
        campos(LeerMapeoFormularioExcel(input$archivo_mapeo))
        racafeNotify(session, "Mapeo aplicado", "Revise los campos antes de guardar la versión.", type = "success")
      }, error = function(e) {
        racafeNotify(session, "No fue posible aplicar el mapeo", conditionMessage(e), type = "error")
      })
    })

    output$plantilla_mapeo <- downloadHandler(
      filename = function() "mapeo_campos_FT-GN-05.xlsx",
      content = function(file) {
        datos <- dplyr::select(campos(), dplyr::all_of(.FOR_COLUMNAS_MAPEO))
        openxlsx::write.xlsx(datos, file, overwrite = TRUE)
      }
    )

    output$descargar_pdf <- downloadHandler(
      filename = function() {
        formulario <- ObtenerFormularioCatalogo(input$formulario %||% "FORM_HABEAS")
        paste0(formulario$codigo_documento, "_v", formulario$version, ".pdf")
      },
      content = function(file) {
        formulario <- ObtenerFormularioCatalogo(input$formulario %||% "FORM_HABEAS")
        origen <- .for_ruta_absoluta(formulario$archivo)
        if (!file.exists(origen) || !file.copy(origen, file, overwrite = TRUE)) {
          stop("El PDF vigente no está disponible.", call. = FALSE)
        }
      },
      contentType = "application/pdf"
    )

    TablaVancouver(
      "tabla_campos", data = reactive(campos()), page_size = 10,
      nombre_archivo = "mapeo_formulario_pdf",
      col_labels = c(Orden = "N.º", CodigoCampo = "Respuesta", CampoPdf = "Campo PDF",
                     CampoSi = "Campo SI", CampoNo = "Campo NO"),
      footer = reactive(paste(nrow(campos()), "campos configurados"))
    )

    observeEvent(input$guardar_formulario, {
      formulario <- list(
        codigo = input$codigo %||% "", codigo_documento = input$codigo_documento %||% "",
        nombre = input$nombre %||% "", version = input$version,
        fecha_formato = input$fecha_formato %||% "", activo = isTRUE(input$activo),
        campos = campos(), finalidades = .FOR_FINALIDADES_FT_GN_05, analisis = analisis()
      )
      pendiente(formulario)
      racafeConfirm(
        session, "confirmar_guardado", "Guardar plantilla PDF",
        "Se conservará la versión anterior y el portal utilizará la versión indicada.",
        confirm_label = "Guardar", ns = session$ns
      )
    })

    observeEvent(input$confirmar_guardado, {
      if (!autorizado() || !isTRUE(input$confirmar_guardado) || is.null(pendiente())) return(invisible(NULL))
      tryCatch({
        textos <- lapply(seq_len(nrow(modificaciones())), function(i) {
          fila <- modificaciones()[i, , drop = FALSE]
          list(
            id = fila$Id, pagina = fila$Pagina, texto_original = fila$TextoOriginal,
            nuevo = fila$Nuevo, x = fila$x, y = fila$y, ancho = fila$ancho,
            alto = fila$alto, tamano = fila$tamano
          )
        })
        formulario <- GuardarFormularioCatalogo(
          pendiente(), input$archivo_pdf, usuario(), pendiente()$analisis, textos
        )
        pendiente(NULL)
        racafeUpdateSelect(session, "formulario", choices = .formularios_opciones(),
                           selected = formulario$codigo)
        cargar_formulario(formulario$codigo)
        recarga(recarga() + 1L)
        racafeNotify(
          session, "Plantilla publicada",
          paste(formulario$codigo_documento, "versión", formulario$version, "está disponible en el portal."),
          type = "success"
        )
      }, error = function(e) {
        racafeNotify(session, "No fue posible guardar la plantilla", conditionMessage(e), type = "error")
      })
    }, ignoreInit = TRUE)

    observeEvent(TRUE, cargar_formulario("FORM_HABEAS"), once = TRUE)
  })
}

