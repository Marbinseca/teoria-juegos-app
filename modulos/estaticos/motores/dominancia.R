# =============================================================================
# dominancia.R
# Dominancia estricta y débil, y eliminación iterativa.
# =============================================================================

#' Verificar si estrategia a domina estrictamente a estrategia b para jugador i
#' @param juego JuegoEstatico
#' @param jugador integer
#' @param a integer índice de estrategia dominante
#' @param b integer índice de estrategia dominada
#' @return logical
domina_estrictamente <- function(juego, jugador, a, b) {
  n_jugadores <- length(juego$jugadores)
  estrategias_otros <- lapply(seq_len(n_jugadores), function(j) {
    if (j == jugador) return(NULL)
    seq_along(juego$estrategias[[juego$jugadores[j]]])
  })
  estrategias_otros[[jugador]] <- NULL

  # Generar todas las combinaciones de estrategias de los otros
  grid <- expand.grid(estrategias_otros)
  for (k in seq_len(nrow(grid))) {
    perfil_a <- integer(n_jugadores)
    perfil_b <- integer(n_jugadores)
    idx <- 0
    for (j in seq_len(n_jugadores)) {
      if (j == jugador) {
        perfil_a[j] <- a
        perfil_b[j] <- b
      } else {
        idx <- idx + 1
        perfil_a[j] <- grid[k, idx]
        perfil_b[j] <- grid[k, idx]
      }
    }
    pago_a <- obtener_pago(juego, perfil_a, jugador)
    pago_b <- obtener_pago(juego, perfil_b, jugador)
    if (pago_a <= pago_b) return(FALSE)
  }
  TRUE
}

#' Verificar si estrategia a domina débilmente a estrategia b
domina_debilmente <- function(juego, jugador, a, b) {
  n_jugadores <- length(juego$jugadores)
  estrategias_otros <- lapply(seq_len(n_jugadores), function(j) {
    if (j == jugador) return(NULL)
    seq_along(juego$estrategias[[juego$jugadores[j]]])
  })
  estrategias_otros[[jugador]] <- NULL

  grid <- expand.grid(estrategias_otros)
  estricto_en_alguna <- FALSE
  for (k in seq_len(nrow(grid))) {
    perfil_a <- integer(n_jugadores)
    perfil_b <- integer(n_jugadores)
    idx <- 0
    for (j in seq_len(n_jugadores)) {
      if (j == jugador) {
        perfil_a[j] <- a
        perfil_b[j] <- b
      } else {
        idx <- idx + 1
        perfil_a[j] <- grid[k, idx]
        perfil_b[j] <- grid[k, idx]
      }
    }
    pago_a <- obtener_pago(juego, perfil_a, jugador)
    pago_b <- obtener_pago(juego, perfil_b, jugador)
    if (pago_a < pago_b) return(FALSE)
    if (pago_a > pago_b) estricto_en_alguna <- TRUE
  }
  estricto_en_alguna
}

#' Estrategias dominadas para un jugador
estrategias_dominadas <- function(juego, jugador, tipo = "estricta") {
  n <- length(juego$estrategias[[juego$jugadores[jugador]]])
  dominadas <- integer()
  for (a in seq_len(n)) {
    for (b in seq_len(n)) {
      if (a == b) next
      if (tipo == "estricta") {
        if (domina_estrictamente(juego, jugador, b, a)) {
          dominadas <- c(dominadas, a)
          break
        }
      } else {
        if (domina_debilmente(juego, jugador, b, a)) {
          dominadas <- c(dominadas, a)
          break
        }
      }
    }
  }
  unique(dominadas)
}

#' Eliminación iterativa de estrategias dominadas
#' @param juego JuegoEstatico
#' @param tipo "estricta" | "debil"
#' @return list con juego reducido y pasos
eliminacion_iterativa_dominadas <- function(juego, tipo = "estricta") {
  # Trabajar sobre copia
  juego_actual <- juego
  pasos <- list()

  repeat {
    eliminadas_esta_ronda <- FALSE
    for (j in seq_along(juego$jugadores)) {
      dom <- estrategias_dominadas(juego_actual, j, tipo)
      if (length(dom) > 0) {
        # Eliminar estrategias dominadas
        n_est <- length(juego_actual$estrategias[[juego$jugadores[j]]])
        mantener <- setdiff(seq_len(n_est), dom)
        if (length(mantener) == 0) break  # No eliminar todas

        juego_actual$estrategias[[juego$jugadores[j]]] <- 
          juego_actual$estrategias[[juego$jugadores[j]]][mantener]

        # Reducir matriz/array de pagos
        juego_actual$pagos <- reducir_pagos(juego_actual$pagos, j, mantener)

        pasos[[length(pasos) + 1]] <- list(
          jugador = j,
          eliminadas = juego$estrategias[[juego$jugadores[j]]][dom],
          restantes = juego_actual$estrategias[[juego$jugadores[j]]]
        )
        eliminadas_esta_ronda <- TRUE
        break  # Una eliminación por ronda para trazabilidad
      }
    }
    if (!eliminadas_esta_ronda) break
  }

  list(
    juego_reducido = juego_actual,
    pasos = pasos,
    n_pasos = length(pasos)
  )
}

#' Reducir matriz/array de pagos eliminando índices
reducir_pagos <- function(pagos, jugador, mantener) {
  if (is.matrix(pagos)) {
    if (jugador == 1) {
      pagos[mantener, , drop = FALSE]
    } else {
      pagos[, mantener, drop = FALSE]
    }
  } else if (is.array(pagos)) {
    dims <- dim(pagos)
    dims[jugador] <- length(mantener)
    # Reconstruir
    indices <- lapply(seq_along(dims), function(d) {
      if (d == jugador) mantener else seq_len(dims[d])
    })
    subarray <- do.call(`[`, c(list(pagos), indices, list(drop = FALSE)))
    subarray
  } else {
    pagos
  }
}