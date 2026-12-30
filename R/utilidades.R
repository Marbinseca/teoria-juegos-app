# =============================================================================
# utilidades.R
# Helpers comunes: lectura de YAML, carga de JSON, etc.
# =============================================================================

#' Leer archivo YAML
leer_yaml <- function(ruta) {
  if (!file.exists(ruta)) stop(sprintf("No existe: %s", ruta))
  if (!requireNamespace("yaml", quietly = TRUE)) {
    stop("Paquete 'yaml' requerido. Instala con install.packages('yaml')")
  }
  yaml::read_yaml(ruta)
}

#' Leer archivo JSON
leer_json <- function(ruta) {
  if (!file.exists(ruta)) stop(sprintf("No existe: %s", ruta))
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop("Paquete 'jsonlite' requerido. Instala con install.packages('jsonlite')")
  }
  jsonlite::read_json(ruta, simplifyVector = TRUE)
}

#' Escribir archivo JSON
escribir_json <- function(objeto, ruta) {
  if (!requireNamespace("jsonlite", quietly = TRUE)) {
    stop("Paquete 'jsonlite' requerido")
  }
  dir.create(dirname(ruta), recursive = TRUE, showWarnings = FALSE)
  jsonlite::write_json(objeto, ruta, pretty = TRUE, auto_unbox = TRUE)
  invisible(TRUE)
}

#' Normalizar ruta (para Windows)
normalizar_ruta <- function(ruta) {
  gsub("\\\\", "/", ruta)
}

#' Timestamp legible
timestamp_legible <- function() {
  format(Sys.time(), "%Y-%m-%d %H:%M:%S")
}