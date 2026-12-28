# Constantes del módulo Solicitudes ----
# Opciones, alias y límites de las solicitudes
.SOL_DOCUMENTOS <- c("RUT" = "DOC_RUT",
                     "Certificado de existencia y representación legal" = "DOC_CERL",
                     "Autorización de tratamiento de datos" = "FORM_HABEAS")
.SOL_TIPOS_DOCUMENTO <- c("NIT", "CC", "CE", "PASAPORTE")
.SOL_EJEMPLOS_DOCUMENTO <- c(NIT = "900123456-8", CC = "1020304050", CE = "123456",
                             PASAPORTE = "AB123456")
.SOL_COLUMNAS_MASIVAS <- c("Nombre", "TipoDocumento", "NumeroDocumento", "Correo")
.SOL_MAPA_DOCUMENTOS <- c(RUT = "DOC_RUT", CERL = "DOC_CERL", HABEAS = "FORM_HABEAS",
                          HABEAS_DATA = "FORM_HABEAS", DOC_RUT = "DOC_RUT", DOC_CERL = "DOC_CERL",
                          FORM_HABEAS = "FORM_HABEAS")
# Días máximos desde la expedición; 0 acepta cualquier fecha
.SOL_VIGENCIA_DOCUMENTO <- 30L
.SOL_MAX_VIGENCIA_DOCUMENTO <- 365L
.SOL_MAX_ARCHIVO <- 10 * 1024^2
.SOL_MAX_FILAS <- 100L
