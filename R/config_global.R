# =============================================================================
# config_global.R
# Carga y acceso a la configuración global.
# =============================================================================

.estado_config <- new.env(parent = emptyenv())
.estado_config$config <- NULL
.estado_config$vocabulario <- NULL
.estado_config$esquema <- NULL

#' Cargar toda la configuración
cargar_configuracion <- function(ruta_config = "datos/config") {
  .estado_config$config <- leer_yaml(file.path(ruta_config, "config_global.yml"))
  .estado_config$vocabulario <- leer_yaml(file.path(ruta_config, "eventos_estandar.yml"))
  .estado_config$esquema <- leer_yaml(file.path(ruta_config, "esquema_manifiesto.yml"))

  # Inicializar logger con la config
  cfg <- .estado_config$config
  inicializar_logger(
    nivel = cfg$logging$nivel %||% "INFO",
    archivo = cfg$logging$archivo,
    consola = isTRUE(cfg$logging$consola)
  )

  log_info("Configuración global cargada")
  invisible(TRUE)
}

#' Obtener configuración
obtener_config <- function() .estado_config$config

#' Obtener vocabulario de eventos
obtener_vocabulario <- function() .estado_config$vocabulario

#' Obtener esquema de manifiesto
obtener_esquema <- function() .estado_config$esquema

#' Obtener una clave de configuración con notación de puntos
#' @param clave character (ej. "juegos.max_jugadores")
obtener_clave <- function(clave, default = NULL) {
  partes <- strsplit(clave, "\\.")[[1]]
  valor <- .estado_config$config
  for (p in partes) {
    if (is.null(valor[[p]])) return(default)
    valor <- valor[[p]]
  }
  valor
}

# Operador %||% (si no existe)
if (!exists("%||%")) {
  `%||%` <- function(a, b) if (is.null(a)) b else a
}