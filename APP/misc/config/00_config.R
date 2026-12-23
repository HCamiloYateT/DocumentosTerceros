# Configuración de persistencia ----
# Raíz de datos, configurable por ambiente
DOCUMENTOS_DATA_PATH <- Sys.getenv("DOCUMENTOS_DATA_PATH", file.path(.ruta_app, "data"))
DOCUMENTOS_DATA_PATH <- normalizePath(DOCUMENTOS_DATA_PATH, winslash = "/", mustWork = FALSE)

# Carpetas del almacenamiento
.RUTAS_DOCUMENTOS <- list(raiz = DOCUMENTOS_DATA_PATH,
                          catalogos = file.path(DOCUMENTOS_DATA_PATH, "catalogos"),
                          indices = file.path(DOCUMENTOS_DATA_PATH, "indices"),
                          solicitudes = file.path(DOCUMENTOS_DATA_PATH, "solicitudes"),
                          bloqueos = file.path(DOCUMENTOS_DATA_PATH, "bloqueos"),
                          temporales = file.path(DOCUMENTOS_DATA_PATH, "temporales"))

# Vigencia predeterminada del enlace y versión del esquema de datos
DOCUMENTOS_VIGENCIA_DIAS <-
  suppressWarnings(as.integer(Sys.getenv("DOCUMENTOS_VIGENCIA_DIAS", "7")))
if (is.na(DOCUMENTOS_VIGENCIA_DIAS) || DOCUMENTOS_VIGENCIA_DIAS < 1L) DOCUMENTOS_VIGENCIA_DIAS <- 7L
DOCUMENTOS_SCHEMA_VERSION <- 2L

# Un canal de mayor prioridad reemplaza al canal principal registrado
.PRIORIDAD_CANALES <- c(ENLACE = 1L, QR = 2L, CORREO = 3L)

# Requisitos que puede incluir una solicitud
.REQUISITOS_BASE <- tibble::tribble(
  ~CodigoRequisito, ~TipoRequisito, ~NombreRequisito, ~Obligatorio, ~RequiereFirma,
  "DOC_RUT", "DOCUMENTO", "RUT", TRUE, FALSE,
  "DOC_CERL", "DOCUMENTO", "Certificado de existencia y representación legal", TRUE, FALSE,
  "FORM_HABEAS", "FORMULARIO", "Autorización de tratamiento de datos personales", TRUE, TRUE
)

# Estados del ciclo de vida de una solicitud
.ESTADOS_SOLICITUD <- c("BORRADOR", "GENERADA", "ENVIADA", "EN_DILIGENCIAMIENTO", "RECIBIDA",
                        "EN_REVISION", "APROBADA", "RECHAZADA", "CORRECCION_SOLICITADA", "VENCIDA",
                        "CANCELADA")
