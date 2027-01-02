# =============================================================================
# registro.R
# Registro central de módulos. Almacena los manifiestos cargados y permite
# consultarlos por id, tipo u orden.
# =============================================================================

.estado_registro <- new.env(parent = emptyenv())
.estado_registro$modulos <- list()
.estado_registro$inicializado <- FALSE

#' Inicializar registro
inicializar_registro <- function() {
  .estado_registro$modulos <- list()
  .estado_registro$inicializado <- TRUE
  log_info("Registro inicializado")
  invisible(TRUE)
}

#' Registrar un módulo
registrar_modulo <- function(manifiesto) {
  id <- manifiesto$id
  if (id %in% names(.estado_registro$modulos)) {
    log_warn(sprintf("Módulo '%s' ya registrado; se sobrescribe", id))
  }
  .estado_registro$modulos[[id]] <- manifiesto
  log_info(sprintf("Módulo registrado: %s (v%s)", id, manifiesto$version))
  invisible(TRUE)
}

#' Obtener un módulo por id
obtener_modulo <- function(id) {
  .estado_registro$modulos[[id]]
}

#' Listar todos los módulos
listar_modulos <- function() {
  .estado_registro$modulos
}

#' Listar módulos por tipo
listar_modulos_por_tipo <- function(tipo) {
  Filter(function(m) m$tipo == tipo, .estado_registro$modulos)
}

#' Listar módulos ordenados por 'orden'
listar_modulos_ordenados <- function() {
  mods <- .estado_registro$modulos
  if (length(mods) == 0) return(list())
  ordenes <- sapply(mods, function(m) m$orden)
  mods[order(ordenes)]
}

#' Verificar que un módulo está registrado
modulo_registrado <- function(id) {
  id %in% names(.estado_registro$modulos)
}

#' Verificar dependencias entre módulos
verificar_dependencias <- function() {
  mods <- .estado_registro$modulos
  dependencias_ok <- TRUE
  for (id in names(mods)) {
    deps <- mods[[id]]$depende_de
    if (length(deps) > 0) {
      faltantes <- setdiff(deps, names(mods))
      if (length(faltantes) > 0) {
        dependencias_ok <- FALSE
        log_error(sprintf("Módulo '%s' depende de módulos no registrados: %s",
                          id, paste(faltantes, collapse = ", ")))
      }
    }
  }
  invisible(dependencias_ok)
}