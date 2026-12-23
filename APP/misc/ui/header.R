# Encabezado ----
# Marca, identidad del usuario y actualización de datos
header <- bs4Dash::bs4DashNavbar(
  status = "white", border = FALSE,
  # Solo el logo enlaza al portal; dashboardBrand() enlazaría también el título
  title = tags$div(
    class = "brand-link template-brand",
    tags$a(href = url_portal, target = "_blank",
           tags$img(src = paste0(.url_compartido, "/img/logo2.png"), alt = "Portal de analítica")),
    tags$span(class = "brand-text", tit_app)
  ),
  leftUi = tags$li(
    class = "dropdown template-user",
    uiOutput("user", inline = TRUE),
    tags$span(class = "template-user-separador", `aria-hidden` = "true", "|"),
    uiOutput("groups", inline = TRUE),
    tags$div(
      class = "template-acciones",
      tagAppendAttributes(
        racafeForms::racafeButton("BTN_Actualizar", NULL, icon = "sync", variant = "ghost",
                                  size = "md", title = "Actualizar"),
        `aria-label` = "Actualizar"
      )
    )
  )
)
# bs4Dash siempre dibuja el botón del controlbar; se retira porque la app no lo usa
header[[1]] <- htmltools::tagQuery(header[[1]])$
  find("#controlbar-toggle")$parent()$remove()$allTags()
