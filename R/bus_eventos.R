# =============================================================================
# bus_eventos.R
# Bus de comunicación desacoplado entre módulos.
# Los módulos publican y escuchan eventos; no se llaman entre sí.
# =============================================================================

.estado_bus <- new.env(parent = emptyenv())
.estado_bus$suscriptores <- list()
.estado_bus$historial <- list()
.estado_bus$max_historial <- 1000
.estado_bus$vocabulario <- NULL

#' Inicializar bus
inicializar_bus <- function(vocabulario = NULL) {
  .estado_bus$suscriptores <- list()
  .estado_bus$historial <- list()
  .estado_bus$vocabulario <- vocabulario
  log_info("Bus de eventos inicializado")
  invisible(TRUE)
}

#' Suscribir un callback a un evento
#' @param evento character
#' @param callback función(payload)
#' @param id_suscriptor character opcional (para desuscribir)
#' @return id del suscriptor
suscribir <- function(evento, callback, id_suscriptor = NULL) {
  if (is.null(id_suscriptor)) {
    id_suscriptor <- paste0("sub_", length(.estado_bus$suscriptores) + 1)
  }
  if (is.null(.estado_bus$suscriptores[[evento]])) {
    .estado_bus$suscriptores[[evento]] <- list()
  }
  .estado_bus$suscriptores[[evento]][[id_suscriptor]] <- callback
  log_debug(sprintf("Suscriptor '%s' registrado en '%s'", id_suscriptor, evento))
  invisible(id_suscriptor)
}

#' Desuscribir
desuscribir <- function(evento, id_suscriptor) {
  if (!is.null(.estado_bus$suscriptores[[evento]])) {
    .estado_bus$suscriptores[[evento]][[id_suscriptor]] <- NULL
  }
  invisible(TRUE)
}

#' Publicar un evento
#' @param evento character
#' @param payload list
#' @param modulo_id character opcional (para validar permisos)
publicar <- function(evento, payload = list(), modulo_id = NULL) {
  # Validar si hay vocabulario
  if (!is.null(.estado_bus$vocabulario)) {
    valido <- tryCatch({
      validar_evento(evento, .estado_bus$vocabulario)
      validar_payload(evento, payload, .estado_bus$vocabulario)
      if (!is.null(modulo_id)) {
        validar_permiso_publicar(modulo_id, evento, .estado_bus$vocabulario)
      }
      TRUE
    }, error = function(e) {
      log_error(sprintf("Error validando evento '%s': %s", evento, e$message))
      FALSE
    })
    if (!isTRUE(valido)) return(invisible(FALSE))
  }

  # Guardar en historial
  entrada <- list(
    evento = evento,
    payload = payload,
    timestamp = Sys.time(),
    modulo_id = modulo_id
  )
  .estado_bus$historial[[length(.estado_bus$historial) + 1]] <- entrada
  if (length(.estado_bus$historial) > .estado_bus$max_historial) {
    .estado_bus$historial <- tail(.estado_bus$historial, .estado_bus$max_historial)
  }

  # Notificar suscriptores
  subs <- .estado_bus$suscriptores[[evento]]
  if (!is.null(subs) && length(subs) > 0) {
    for (id in names(subs)) {
      tryCatch({
        subs[[id]](payload)
      }, error = function(e) {
        log_error(sprintf("Error en suscriptor '%s' de '%s': %s", id, evento, e$message))
      })
    }
  }

  log_debug(sprintf("Evento publicado: %s (%d suscriptores)", evento, length(subs)))
  invisible(TRUE)
}

#' Obtener historial de eventos
obtener_historial <- function(evento = NULL) {
  if (is.null(evento)) return(.estado_bus$historial)
  Filter(function(e) e$evento == evento, .estado_bus$historial)
}

#' Limpiar historial
limpiar_historial <- function() {
  .estado_bus$historial <- list()
  invisible(TRUE)
}