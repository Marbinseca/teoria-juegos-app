# =============================================================================
# logger.R
# Sistema de logging simple, con niveles y salida a consola y archivo.
# =============================================================================

.estado_logger <- new.env(parent = emptyenv())
.estado_logger$nivel <- "INFO"
.estado_logger$archivo <- NULL
.estado_logger$consola <- TRUE

#' Inicializar logger
inicializar_logger <- function(nivel = "INFO", archivo = NULL, consola = TRUE) {
  .estado_logger$nivel <- toupper(nivel)
  .estado_logger$archivo <- archivo
  .estado_logger$consola <- consola

  if (!is.null(archivo)) {
    dir.create(dirname(archivo), recursive = TRUE, showWarnings = FALSE)
    if (!file.exists(archivo)) file.create(archivo)
  }
  invisible(TRUE)
}

.niveles <- c("DEBUG" = 1, "INFO" = 2, "WARN" = 3, "ERROR" = 4)

.log <- function(nivel, mensaje, ...) {
  nivel_actual <- .estado_logger$nivel
  if (.niveles[[nivel]] < .niveles[[nivel_actual]]) return(invisible(NULL))

  timestamp <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  linea <- sprintf("[%s] [%s] %s", timestamp, nivel, mensaje)

  if (.estado_logger$consola) {
    message(linea)
  }
  if (!is.null(.estado_logger$archivo)) {
    cat(linea, "\n", file = .estado_logger$archivo, append = TRUE)
  }
  invisible(NULL)
}

log_debug <- function(mensaje, ...) .log("DEBUG", mensaje, ...)
log_info  <- function(mensaje, ...) .log("INFO", mensaje, ...)
log_warn  <- function(mensaje, ...) .log("WARN", mensaje, ...)
log_error <- function(mensaje, ...) .log("ERROR", mensaje, ...)