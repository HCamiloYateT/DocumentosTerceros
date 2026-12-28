# Lector actual del portal sobre varios PDF, sin guardar nada ----
# Uso interno de comparar.py: Rscript lector_actual.R DOC_RUT=a.pdf DOC_CERL=b.pdf
args <- commandArgs(trailingOnly = TRUE)
ruta <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[[1L]])
lector <- file.path(dirname(normalizePath(ruta)), "..", "PORTAL", "app", "document_reader.R")

# Carga solo las funciones y constantes privadas, no la ejecución del portal
for (e in parse(lector, encoding = "UTF-8")) {
  if (is.call(e) && identical(e[[1L]], as.name("<-")) && is.name(e[[2L]]) &&
      startsWith(as.character(e[[2L]]), ".") && !identical(e[[2L]], as.name(".ruta_app"))) eval(e)
}

# Mismo orden que el portal: identidad, fecha y administradores
leer <- function(arg) {
  codigo <- sub("=.*$", "", arg)
  path <- sub("^[^=]*=", "", arg)
  inicio <- Sys.time()
  salida <- tryCatch({
    .validar_documento(path, codigo, NA_integer_)
    texto <- .cerl_norm(paste(pdftools::pdf_text(path), collapse = " "))
    fecha <- .fecha_expedicion(texto, .documentos[[codigo]]$fecha)
    if (is.na(fecha)) stop("No se encontró la fecha de expedición del documento.")
    filas <- if (codigo == "DOC_RUT") .leer_rut(path) else .leer_cerl(path)
    list(fecha = format(fecha), administradores = filas)
  }, error = function(e) list(error = conditionMessage(e)))
  salida$segundos <- as.numeric(difftime(Sys.time(), inicio, units = "secs"))
  salida
}
cat(jsonlite::toJSON(lapply(args, leer), auto_unbox = TRUE, na = "null", digits = 3))
