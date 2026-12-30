# =============================================================================
# delta_critico.R
# Cálculo del factor de descuento crítico para sostenibilidad de perfiles.
# =============================================================================

#' Calcular δ crítico para un perfil (cooperación) con grim trigger
#' @param juego_base JuegoEstatico (2 jugadores)
#' @param perfil_coop integer vector (índices del perfil de cooperación)
#' @param perfil_castigo integer vector (índices del perfil de castigo)
#' @return list con δ crítico y condición
delta_critico_grim <- function(juego_base, perfil_coop, perfil_castigo) {
  pagos <- pagos_juego_base(juego_base)
  A <- pagos$A; B <- pagos$B

  # Pagos de cooperación
  u_coop <- c(A[perfil_coop[1], perfil_coop[2]], B[perfil_coop[1], perfil_coop[2]])
  # Pagos de castigo
  u_cast <- c(A[perfil_castigo[1], perfil_castigo[2]], B[perfil_castigo[1], perfil_castigo[2]])

  # Para cada jugador, calcular la tentación (mejor desviación de cooperación)
  tentaciones <- numeric(2)
  for (j in 1:2) {
    if (j == 1) {
      mejor_desv <- max(A[, perfil_coop[2]])
    } else {
      mejor_desv <- max(B[perfil_coop[1], ])
    }
    tentaciones[j] <- mejor_desv
  }

  # Condición de incentivo: (1-δ) * tentación + δ * castigo <= (1-δ) * coop + δ * coop
  # Despejando: δ >= (tentación - coop) / (tentación - castigo)
  deltas_criticos <- numeric(2)
  for (j in 1:2) {
    numerador <- tentaciones[j] - u_coop[j]
    denominador <- tentaciones[j] - u_cast[j]
    deltas_criticos[j] <- if (abs(denominador) < 1e-10) {
      if (numerador <= 0) 0 else Inf
    } else {
      numerador / denominador
    }
  }

  delta_critico <- max(deltas_criticos)

  list(
    delta_critico = delta_critico,
    deltas_por_jugador = deltas_criticos,
    u_coop = u_coop,
    u_castigo = u_cast,
    tentaciones = tentaciones,
    sostenible_si = sprintf("delta >= %.4f", delta_critico)
  )
}

#' Calcular δ crítico para un perfil con castigo óptimo (Abreu)
#' @param juego_base JuegoEstatico
#' @param perfil_coop integer vector
#' @return list con δ crítico óptimo
delta_critico_optimo <- function(juego_base, perfil_coop) {
  # Simplificación: usar el peor perfil posible como castigo
  pagos <- pagos_juego_base(juego_base)
  A <- pagos$A; B <- pagos$B

  # Encontrar el perfil que minimiza el pago de cada jugador
  # (castigo más severo posible)
  min_j1 <- which(A == min(A), arr.ind = TRUE)[1, ]
  min_j2 <- which(B == min(B), arr.ind = TRUE)[1, ]

  # Probar con ambos como castigo
  res1 <- delta_critico_grim(juego_base, perfil_coop, min_j1)
  res2 <- delta_critico_grim(juego_base, perfil_coop, min_j2)

  if (res1$delta_critico <= res2$delta_critico) {
    res1$perfil_castigo <- min_j1
    res1
  } else {
    res2$perfil_castigo <- min_j2
    res2
  }
}

#' Calcular δ crítico para un perfil con tit-for-tat (heurística)
delta_critico_tit_for_tat <- function(juego_base, perfil_coop) {
  # Tit-for-tat: si el otro coopera, coopera; si no, castiga un período
  # Condición aproximada: δ >= (T - R) / (T - P) (igual que grim trigger
  # para el primer período de castigo)
  delta_critico_grim(juego_base, perfil_coop,
                     perfil_castigo = c(1, 1))  # simplificación
}