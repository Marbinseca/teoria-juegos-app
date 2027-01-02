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
  if (!es_nash_puro(juego, perfil)) return(FALSE)
  if (length(juego$jugadores) != 2) return(FALSE)

  # Construir perturbaciones independientes para el oponente:
  # asignar 1-(k-1)epsilon a la estrategia del perfil y epsilon a cada alternativa.
  n_jugadores <- length(juego$jugadores)
  for (j in seq_len(n_jugadores)) {
    oponente <- if (j == 1) 2 else 1
    n_est <- length(juego$estrategias[[juego$jugadores[j]]])
    n_oponente <- length(juego$estrategias[[juego$jugadores[oponente]]])
    creencia <- rep(epsilon, n_oponente)
    creencia[perfil[oponente]] <- 1 - (n_oponente - 1) * epsilon
    if (creencia[perfil[oponente]] < 0) return(FALSE)

    pagos_esperados <- if (j == 1) {
      as.vector(juego$pagos[[1]] %*% creencia)
    } else {
      as.vector(creencia %*% juego$pagos[[2]])
    }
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