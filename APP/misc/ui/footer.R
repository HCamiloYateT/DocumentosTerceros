# Badge de entorno y pie corporativo ----
# Etiquetas por ambiente
.badge_catalog <- c(prototipo = "PROTOTIPO", pruebas = "PRUEBAS", staging = "STAGING",
                    produccion = "PRODUCCIÓN", demo = "DEMO", mantenimiento = "MANT.", ninguno = "")

# Distintivo del ambiente; un valor desconocido se muestra como prototipo
app_badge <- function(estado = badge_estado) {
  key <- tolower(trimws(estado))
  if (!key %in% names(.badge_catalog)) key <- "prototipo"
  tags$span(class = paste("app-badge", paste0("app-badge--", key)), .badge_catalog[[key]])
}

# Pie de página con distintivo y logo
footer <- bs4Dash::bs4DashFooter(
  left = app_badge(),
  right = tags$img(src = paste0(.url_compartido, "/img/logo.png"), alt = "Racafé", height = "40"),
  fixed = TRUE
)
