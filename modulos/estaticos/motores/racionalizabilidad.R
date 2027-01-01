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
  # En juegos bilaterales, la existencia de una creencia mixta que hace a
  # "estrategia" una mejor respuesta se verifica mediante un modelo lineal.
  if (length(juego$jugadores) == 2) {
    if (!requireNamespace("lpSolve", quietly = TRUE)) {
      stop("Paquete 'lpSolve' requerido. Instala con install.packages('lpSolve')")
    }
    if (jugador == 1) {
      A <- juego$pagos[[1]]
      alternativas <- setdiff(seq_len(nrow(A)), estrategia)
      if (length(alternativas) == 0) return(TRUE)
      restricciones <- t(vapply(alternativas, function(a) {
        A[estrategia, ] - A[a, ]
      }, numeric(ncol(A))))
      dimension <- ncol(A)
    } else {
      B <- juego$pagos[[2]]
      alternativas <- setdiff(seq_len(ncol(B)), estrategia)
      if (length(alternativas) == 0) return(TRUE)
      restricciones <- t(vapply(alternativas, function(a) {
        B[, estrategia] - B[, a]
      }, numeric(nrow(B))))
      dimension <- nrow(B)
    }
    restricciones <- rbind(restricciones, rep(1, dimension))
    direcciones <- c(rep(">=", nrow(restricciones) - 1), "=")
    lados <- c(rep(0, nrow(restricciones) - 1), 1)
    solucion <- lpSolve::lp(
      direction = "max",
      objective.in = rep(0, dimension),
      const.mat = restricciones,
      const.dir = direcciones,
      const.rhs = lados
    )
    return(solucion$status == 0)
  }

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