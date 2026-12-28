# Funciones del módulo Inicio ----
# Porcentaje de registros que cumplen una condición
.inicio_porcentaje <- function(condicion) {
  if (!length(condicion)) return(0)
  round(100 * sum(condicion, na.rm = TRUE) / length(condicion), 1)
}

# Cantidad y porcentaje para una caja de valor
.inicio_indicador <- function(condicion) {
  list(cantidad = sum(condicion, na.rm = TRUE), porcentaje = .inicio_porcentaje(condicion))
}

# Formato con cantidad y porcentaje
.inicio_formatear_indicador <- function(valor) {
  cantidad <- formatC(valor$cantidad, format = "f", digits = 0, big.mark = ".", decimal.mark = ",")
  porcentaje <- formatC(valor$porcentaje, format = "f", digits = 1, decimal.mark = ",")
  tags$span(cantidad, tags$small(paste0(" (", porcentaje, "%)")))
}

# Formato solo con cantidad
.inicio_formatear_cantidad <- function(valor) {
  tags$span(formatC(valor$cantidad, format = "f", digits = 0, big.mark = ".", decimal.mark = ","))
}

# Fecha y hora de Colombia
.inicio_formatear_fecha <- function(fecha) {
  format(fecha, "%d/%m/%Y %H:%M:%S", tz = "America/Bogota")
}

# Cruza las solicitudes con sus terceros para la tabla
.inicio_datos_tabla <- function(solicitudes) {
  terceros <- ListarTerceros() %>%
    transmute(CodigoTercero,
              NIT = if_else(TipoIdentificacion == "NIT", NumeroIdentificacion, NA_character_),
              RazonSocial = NombreRazonSocial)
  # Agrega el tercero, formatea las fechas y ordena las columnas
  solicitudes %>%
    left_join(terceros, by = "CodigoTercero") %>%
    mutate(across(c(CreadoEn, EnviadoEn, AbiertoEn, VenceEn), .inicio_formatear_fecha)) %>%
    select(CodigoSolicitud, CodigoTercero, NIT, RazonSocial, CreadoPor, CreadoEn, CanalPrincipal,
           EnviadoEn, AbiertoEn, TotalAperturas, Estado, VenceEn, PorcentajeCompletitud)
}

# Filtra las solicitudes según la caja seleccionada
.inicio_filtrar_solicitudes <- function(solicitudes, filtro) {
  condicion <- switch(
    filtro,
    ENVIADAS = !is.na(solicitudes$EnviadoEn),
    PENDIENTES = !solicitudes$CanalPrincipal %in% c("CORREO", "QR"),
    ABIERTAS = solicitudes$TotalAperturas > 0,
    COMPLETAS = solicitudes$PorcentajeCompletitud >= 100,
    VENCIDAS = !is.na(solicitudes$VenceEn) &
    solicitudes$VenceEn < as.POSIXct(Sys.time(), tz = "UTC") &
      solicitudes$PorcentajeCompletitud < 100,
    rep(TRUE, nrow(solicitudes))
  )
  solicitudes[condicion, , drop = FALSE]
}

# Nombre visible del filtro
.inicio_etiqueta_filtro <- function(filtro) {
  switch(filtro, CREADAS = "Creadas", ENVIADAS = "Enviadas", PENDIENTES = "Pendientes",
         ABIERTAS = "Abiertas", COMPLETAS = "Completas", VENCIDAS = "Vencidas", "Creadas")
}

# Reúne enlace, QR y correo de una solicitud existente
.inicio_resultado_compartir <- function(codigo_solicitud) {
  solicitudes <- ListarSolicitudes()
  solicitud <- solicitudes[match(codigo_solicitud, solicitudes$CodigoSolicitud), ]
  terceros <- ListarTerceros()
  tercero <- terceros[match(solicitud$CodigoTercero, terceros$CodigoTercero), ]
  requisitos <- ListarRequisitosSolicitudes(codigo_solicitud)
  vigencia_dias <- DOCUMENTOS_VIGENCIA_DIAS
  if (!is.na(solicitud$EnviadoEn) && !is.na(solicitud$VenceEn)) {
    vigencia_dias <- max(1L,
                         as.integer(round(difftime(solicitud$VenceEn, solicitud$EnviadoEn,
                                                   units = "days"))))
  }
  datos <- list(nombre = tercero$NombreRazonSocial, correo = tercero$CorreoContacto,
                documentos = requisitos$CodigoRequisito,
                vigencias = stats::setNames(requisitos$VigenciaDias, requisitos$CodigoRequisito),
                vigencia_dias = vigencia_dias)
  enlace <- ConstruirEnlaceSolicitud(codigo_solicitud)
  vence <- if (is.na(solicitud$VenceEn)) {
    as.POSIXct(Sys.time(), tz = "UTC") + as.difftime(vigencia_dias, units = "days")
  } else {
    solicitud$VenceEn
  }
  vencimiento <- .sol_formatear_vencimiento(vence)
  list(codigo = codigo_solicitud, datos = datos, correo_destino = datos$correo, enlace = enlace,
       vencimiento = vencimiento, correo = .sol_render_correo(datos, enlace, vencimiento),
       qr = .sol_qr_data_uri(enlace), estado_correo = "PENDIENTE",
       detalle_correo = "El correo aún no se ha enviado.")
}

# Acciones para compartir una solicitud aún no enviada
.inicio_acciones_compartir <- function(solicitud, ns) {
  if (solicitud$CanalPrincipal %in% c("CORREO", "QR")) return(NULL)
  resultado <- .inicio_resultado_compartir(solicitud$CodigoSolicitud)
  racafeForms::racafeDetailSection(
    "Compartir con el tercero",
    p("Esta solicitud todavía no se ha compartido por correo o código QR."),
    racafeForms::racafeInputReadOnly("inicio_enlace", "Enlace", value = resultado$enlace, ns = ns),
    racafeForms::racafeActionBar(
      left = tagList(
        racafeForms::racafeCopyButton("inicio_copiar_enlace", "Copiar enlace",
                                      text = resultado$enlace, notify = "Enlace copiado",
                                      ns = ns),
        racafeForms::racafeCopyButton("inicio_copiar_qr", "Copiar QR", image = resultado$qr,
                                      notify = "Código QR copiado", ns = ns)
      ),
      right = racafeForms::racafeButton("inicio_enviar_correo", "Enviar correo",
                                        icon = "paper-plane", ns = ns)
    )
  )
}

# Contenido del modal de cronología
.inicio_cronologia_ui <- function(seleccion, ns) {
  solicitud <- seleccion$data
  # Eventos con fecha legible
  cronologia <- ListarCronologiaSolicitud(solicitud$CodigoSolicitud) %>%
    mutate(Fecha = .inicio_formatear_fecha(Fecha))
  canal <- solicitud$CanalPrincipal
  if (is.na(canal) || !nzchar(canal)) canal <- "SIN ENVÍO"
  racafeForms::racafeStack(
    racafeForms::racafeInfoGrid(racafeForms::racafeInfoItem("Creada por", solicitud$CreadoPor),
                                racafeForms::racafeInfoItem("Canal principal", canal),
                                racafeForms::racafeInfoItem("Aperturas", solicitud$TotalAperturas),
                                racafeForms::racafeInfoItem("Estado", solicitud$Estado)),
    racafeModulos::TablaVancouverDatos(
      cronologia,
      col_labels = c(Fecha = "Fecha (Colombia)", RegistradoPor = "Registrado por")
    ),
    .inicio_acciones_compartir(solicitud, ns)
  )
}
