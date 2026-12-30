# =============================================================================
# verificador.R
# Verifica respuestas de ejercicios y genera feedback semántico.
# =============================================================================

#' Calcular la solución respetando funciones con o sin argumento juego
calcular_solucion_ejercicio <- function(ejercicio, juego) {
  if (length(formals(ejercicio$solucion)) == 0L) {
    ejercicio$solucion()
  } else {
    ejercicio$solucion(juego)
  }
}

#' Verificar una respuesta de ejercicio
#' @param ejercicio list (objeto ejercicio)
#' @param respuesta character (respuesta del usuario)
#' @return list con correcto, solucion, feedback
verificar_ejercicio <- function(ejercicio, respuesta) {
  # Construir juego si es necesario
  juego <- NULL
  if (is.function(ejercicio$construir_juego)) {
    juego <- tryCatch(ejercicio$construir_juego(), error = function(e) NULL)
  } else if (!is.null(ejercicio$juego)) {
    juego <- ejercicio$juego
  }

  # Calcular solución
  solucion <- tryCatch(calcular_solucion_ejercicio(ejercicio, juego), error = function(e) {
    log_error(sprintf("Error calculando solución de '%s': %s", ejercicio$id, e$message))
    NA
  })

  # Comparar
  correcto <- tryCatch(
    ejercicio$comparador(respuesta, solucion),
    error = function(e) FALSE
  )

  # Generar feedback
  feedback <- tryCatch(
    ejercicio$feedback(correcto, respuesta, solucion),
    error = function(e) {
      if (correcto) "Correcto." else "Incorrecto."
    }
  )

  list(
    correcto = correcto,
    solucion = solucion,
    feedback = feedback
  )
}

#' Verificar y publicar al bus
verificar_y_publicar <- function(ejercicio, respuesta) {
  res <- verificar_ejercicio(ejercicio, respuesta)
  publicar("ejercicio_resuelto",
           list(
             ejercicio_id = ejercicio$id,
             respuesta = respuesta,
             correcto = res$correcto,
             feedback = res$feedback
           ),
           modulo_id = "ejercicios")
  res
}