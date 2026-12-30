# =============================================================================
# trembling_hand.R
# Equilibrio perfecto en mano temblorosa (trembling hand perfect equilibrium).
# =============================================================================

#' Verificar si un perfil es trembling hand perfect equilibrium
#' @param juego JuegoEstatico
#' @param perfil integer vector (equilibrio puro)
#' @param epsilon numeric (probabilidad de temblor)
#' @return logical
es_trembling_hand <- function(juego, perfil, epsilon = 1e-6) {
  # Un perfil puro es THPE si es límite de equilibrios totalmente mixtos
  # cuando las probabilidades de error tienden a 0.
  # Aproximación: verificar que el perfil es Nash y que es robusto a
  # perturbaciones pequeñas.

  if (!es_nash_puro(juego, perfil)) return(FALSE)

  # Para cada jugador, verificar que la estrategia del perfil es mejor respuesta
  # a una creencia totalmente mixta con masa epsilon en estrategias alternativas
  n_jugadores <- length(juego$jugadores)

  for (j in seq_len(n_jugadores)) {
    n_est <- length(juego$estrategias[[juego$jugadores[j]]])
    # Creencia: epsilon en cada alternativa, 1 - (n_est-1)*epsilon en perfil
    creencia <- rep(epsilon, n_est)
    creencia[perfil[j]] <- 1 - (n_est - 1) * epsilon

    # Pago esperado de cada estrategia del jugador j dado creencia
    pagos_esperados <- numeric(n_est)
    for (e in seq_len(n_est)) {
      # Calcular pago esperado de e contra creencia de los otros
      # (simplificación: asumir independencia)
      pago <- 0
      for (k in seq_len(n_est)) {
        perfil_k <- perfil
        perfil_k[j] <- e
        pago <- pago + creencia[k] * obtener_pago(juego, perfil_k, j)
      }
      pagos_esperados[e] <- pago
    }

    # La estrategia del perfil debe ser la mejor respuesta
    if (pagos_esperados[perfil[j]] < max(pagos_esperados) - 1e-10) {
      return(FALSE)
    }
  }

  TRUE
}

#' Encontrar todos los THPE
trembling_hand <- function(juego, epsilon = 1e-6) {
  eqs_puros <- nash_puro(juego)
  thpe <- Filter(function(eq) es_trembling_hand(juego, eq$perfil, epsilon), eqs_puros)
  list(
    n_thpe = length(thpe),
    thpe = thpe
  )
}