# =============================================================================
# feedback.R
# Generación de feedback semántico y estadísticas de progreso.
# =============================================================================

.estado_progreso <- new.env(parent = emptyenv())
.estado_progreso$intentos <- list()

#' Registrar intento
registrar_intento <- function(ejercicio_id, correcto) {
  if (is.null(.estado_progreso$intentos[[ejercicio_id]])) {
    .estado_progreso$intentos[[ejercicio_id]] <- list(
      intentos = 0, correctos = 0, historial = list()
    )
  }
  .estado_progreso$intentos[[ejercicio_id]]$intentos <- 
    .estado_progreso$intentos[[ejercicio_id]]$intentos + 1
  if (correcto) {
    .estado_progreso$intentos[[ejercicio_id]]$correctos <- 
      .estado_progreso$intentos[[ejercicio_id]]$correctos + 1
  }
  .estado_progreso$intentos[[ejercicio_id]]$historial[[
    length(.estado_progreso$intentos[[ejercicio_id]]$historial) + 1
  ]] <- correcto
  invisible(TRUE)
}

#' Obtener estadísticas de progreso
obtener_progreso <- function() {
  intentos <- .estado_progreso$intentos
  if (length(intentos) == 0) {
    return(data.frame(
      ejercicio_id = character(), intentos = integer(),
      correctos = integer(), tasa_exito = numeric()
    ))
  }
  df <- data.frame(
    ejercicio_id = names(intentos),
    intentos = vapply(intentos, function(x) x$intentos, integer(1)),
    correctos = vapply(intentos, function(x) x$correctos, integer(1)),
    stringsAsFactors = FALSE
  )
  df$tasa_exito <- df$correctos / pmax(df$intentos, 1)
  df
}

#' Reiniciar progreso
reiniciar_progreso <- function() {
  .estado_progreso$intentos <- list()
  invisible(TRUE)
}