# =============================================================================
# validaciones.R
# Helpers de validación para manifiestos, eventos y estructuras de datos.
# =============================================================================

#' Validar un manifiesto contra el esquema
#' @param manifiesto list cargado desde manifiesto.R
#' @param esquema list cargado desde esquema_manifiesto.yml
#' @return TRUE si es válido; lanza error con detalle si no
validar_manifiesto <- function(manifiesto, esquema) {
  errores <- character()

  # Campos obligatorios
  for (campo in esquema$campos_obligatorios) {
    if (is.null(manifiesto[[campo]])) {
      errores <- c(errores, sprintf("Falta campo obligatorio: %s", campo))
    }
  }

  # Validaciones específicas
  if (!is.null(manifiesto$id) && !grepl("^[a-z][a-z0-9_]*$", manifiesto$id)) {
    errores <- c(errores, "id debe ser snake_case en minúsculas")
  }
  if (!is.null(manifiesto$version) && !grepl("^[0-9]+\\.[0-9]+\\.[0-9]+$", manifiesto$version)) {
    errores <- c(errores, "version debe ser semver (x.y.z)")
  }
  if (!is.null(manifiesto$tipo) && !(manifiesto$tipo %in% esquema$tipos_validos)) {
    errores <- c(errores, sprintf("tipo inválido: %s", manifiesto$tipo))
  }
  if (!is.null(manifiesto$orden) && !is.numeric(manifiesto$orden)) {
    errores <- c(errores, "orden debe ser numérico")
  }

  if (length(errores) > 0) {
    stop(sprintf("Manifiesto inválido:\n  - %s", paste(errores, collapse = "\n  - ")))
  }
  invisible(TRUE)
}

#' Validar que un evento existe en el vocabulario estándar
validar_evento <- function(evento, vocabulario) {
  if (!(evento %in% names(vocabulario$eventos))) {
    stop(sprintf("Evento desconocido: %s", evento))
  }
  invisible(TRUE)
}

#' Validar payload de un evento
validar_payload <- function(evento, payload, vocabulario) {
  definicion <- vocabulario$eventos[[evento]]
  campos_requeridos <- names(definicion$payload)
  faltantes <- setdiff(campos_requeridos, names(payload))
  if (length(faltantes) > 0) {
    stop(sprintf("Payload de '%s' incompleto. Faltan: %s",
                 evento, paste(faltantes, collapse = ", ")))
  }
  invisible(TRUE)
}

#' Validar que un módulo puede publicar un evento
validar_permiso_publicar <- function(modulo_id, evento, vocabulario) {
  definicion <- vocabulario$eventos[[evento]]
  if (!is.null(definicion$publicado_por) &&
      !(modulo_id %in% definicion$publicado_por) &&
      !("sistema" %in% definicion$publicado_por)) {
    log_warn(sprintf("Módulo '%s' publica '%s' sin declararlo en el vocabulario", modulo_id, evento))
  }
  invisible(TRUE)
}