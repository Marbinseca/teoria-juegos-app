# =============================================================================
# optimal_penal_codes.R
# Códigos penales óptimos (Abreu, 1988) para juegos repetidos.
# =============================================================================

#' Encontrar el código penal óptimo para un perfil de cooperación
#' @param juego_base JuegoEstatico
#' @param perfil_coop integer vector
#' @return list con código penal óptimo y δ crítico
optimal_penal_code <- function(juego_base, perfil_coop) {
  pagos <- pagos_juego_base(juego_base)
  A <- pagos$A; B <- pagos$B
  n <- nrow(A); m <- ncol(A)

  # El código penal óptimo para un jugador j es el perfil que minimiza
  # el pago de j, sujeto a que sea un equilibrio de Nash del juego de una etapa
  # (o al menos, que sea sostenible como castigo)

  # Simplificación: buscar el perfil que minimiza el pago de cada jugador
  # entre todos los perfiles puros
  castigos <- list()
  for (j in 1:2) {
    if (j == 1) {
      idx <- which(A == min(A), arr.ind = TRUE)[1, ]
    } else {
      idx <- which(B == min(B), arr.ind = TRUE)[1, ]
    }
    castigos[[j]] <- idx
  }

  # Calcular δ crítico para cada castigo
  deltas <- numeric(2)
  for (j in 1:2) {
    res <- delta_critico_grim(juego_base, perfil_coop, castigos[[j]])
    deltas[j] <- res$delta_critico
  }

  # El código penal óptimo es el que minimiza el δ crítico
  mejor_j <- which.min(deltas)

  list(
    perfil_coop = perfil_coop,
    castigo_j1 = castigos[[1]],
    castigo_j2 = castigos[[2]],
    delta_critico_j1 = deltas[1],
    delta_critico_j2 = deltas[2],
    delta_critico_optimo = min(deltas),
    castigo_optimo = castigos[[mejor_j]]
  )
}

#' Verificar si un perfil de castigo es creíble (es Nash del juego de una etapa)
es_castigo_creible <- function(juego_base, perfil_castigo) {
  es_nash_puro(juego_base, perfil_castigo)
}