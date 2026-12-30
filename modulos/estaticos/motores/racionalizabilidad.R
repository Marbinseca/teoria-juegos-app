# =============================================================================
# racionalizabilidad.R
# Eliminación iterativa de estrategias que nunca son mejor respuesta.
# =============================================================================

#' Verificar si una estrategia es mejor respuesta a alguna creencia
#' @param juego JuegoEstatico
#' @param jugador integer
#' @param estrategia integer
#' @param creencias matriz de creencias sobre estrategias de otros
#' @return logical
es_mejor_respuesta <- function(juego, jugador, estrategia, creencias = NULL) {
  # Una estrategia es mejor respuesta si existe una creencia (distribución)
  # sobre las estrategias de los otros tal que maximiza el pago esperado.
  # Simplificación: verificar si no está estrictamente dominada.
  # Para implementación completa, se requiere programación lineal.

  # Aproximación: verificar si es mejor respuesta a alguna estrategia pura
  # de los otros (condición necesaria, no suficiente)
  n_jugadores <- length(juego$jugadores)
  estrategias_otros <- lapply(seq_len(n_jugadores), function(j) {
    if (j == jugador) return(NULL)
    seq_along(juego$estrategias[[juego$jugadores[j]]])
  })
  estrategias_otros[[jugador]] <- NULL

  grid <- expand.grid(estrategias_otros)
  for (k in seq_len(nrow(grid))) {
    perfil <- integer(n_jugadores)
    idx <- 0
    for (j in seq_len(n_jugadores)) {
      if (j == jugador) {
        perfil[j] <- estrategia
      } else {
        idx <- idx + 1
        perfil[j] <- grid[k, idx]
      }
    }
    pago_actual <- obtener_pago(juego, perfil, jugador)
    es_br <- TRUE
    for (alt in seq_along(juego$estrategias[[juego$jugadores[jugador]]])) {
      if (alt == estrategia) next
      perfil_alt <- perfil
      perfil_alt[jugador] <- alt
      if (obtener_pago(juego, perfil_alt, jugador) > pago_actual) {
        es_br <- FALSE
        break
      }
    }
    if (es_br) return(TRUE)
  }
  FALSE
}

#' Estrategias racionalizables (eliminación iterativa de no-mejor-respuesta)
#' @param juego JuegoEstatico
#' @return list con estrategias racionalizables por jugador
racionalizabilidad <- function(juego) {
  juego_actual <- juego
  pasos <- list()

  repeat {
    eliminadas_esta_ronda <- FALSE
    for (j in seq_along(juego$jugadores)) {
      n_est <- length(juego_actual$estrategias[[juego$jugadores[j]]])
      no_br <- integer()
      for (e in seq_len(n_est)) {
        if (!es_mejor_respuesta(juego_actual, j, e)) {
          no_br <- c(no_br, e)
        }
      }
      if (length(no_br) > 0) {
        mantener <- setdiff(seq_len(n_est), no_br)
        if (length(mantener) == 0) break
        juego_actual$estrategias[[juego$jugadores[j]]] <- 
          juego_actual$estrategias[[juego$jugadores[j]]][mantener]
        juego_actual$pagos <- reducir_pagos(juego_actual$pagos, j, mantener)
        pasos[[length(pasos) + 1]] <- list(
          jugador = j,
          eliminadas = juego$estrategias[[juego$jugadores[j]]][no_br],
          restantes = juego_actual$estrategias[[juego$jugadores[j]]]
        )
        eliminadas_esta_ronda <- TRUE
        break
      }
    }
    if (!eliminadas_esta_ronda) break
  }

  list(
    juego_reducido = juego_actual,
    estrategias_racionalizables = juego_actual$estrategias,
    pasos = pasos,
    n_pasos = length(pasos)
  )
}