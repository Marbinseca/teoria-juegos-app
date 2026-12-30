# =============================================================================
# repetidos_finitos.R
# Juegos repetidos finitos: inducción hacia atrás y paradoja de la cadena.
# =============================================================================

#' Resolver un juego repetido finito por inducción hacia atrás
#' @param juego_repetido JuegoRepetido (horizonte == "finito")
#' @return list con equilibrio y pagos por período
repetidos_finitos <- function(juego_repetido) {
  if (juego_repetido$horizonte != "finito") {
    stop("Este motor solo aplica a horizonte finito")
  }

  T <- juego_repetido$T
  juego_base <- juego_repetido$juego_base

  # En un juego repetido finito, por inducción hacia atrás, el único
  # equilibrio es jugar el equilibrio de Nash del juego de una etapa
  # en cada período (paradoja de la cadena).

  eq_etapa <- nash_puro(juego_base)
  if (length(eq_etapa) == 0) {
    eq_etapa <- nash_mixto(juego_base)
    if (length(eq_etapa) == 0) {
      return(list(
        equilibrio = NULL,
        pagos_por_periodo = NULL,
        pagos_totales = NULL,
        mensaje = "No se encontró equilibrio en el juego de una etapa"
      ))
    }
    # Usar equilibrio mixto
    eq <- eq_etapa[[1]]
    pagos_periodo <- eq$pagos_esperados
  } else {
    eq <- eq_etapa[[1]]
    pagos_periodo <- eq$pagos
  }

  # Pagos totales descontados
  delta <- juego_repetido$delta
  pagos_totales <- pagos_periodo * sum(delta^(0:(T - 1)))

  list(
    equilibrio = eq,
    pagos_por_periodo = rep(list(pagos_periodo), T),
    pagos_totales = pagos_totales,
    T = T,
    delta = delta,
    mensaje = "Por inducción hacia atrás, se juega el equilibrio de la etapa en cada período"
  )
}

#' Verificar si hay cooperación sostenible en horizonte finito
cooperacion_finito_sostenible <- function(juego_repetido, perfil_coop) {
  # En horizonte finito, la cooperación no es sostenible en el último período
  # (por inducción hacia atrás). Solo podría sostenerse en períodos anteriores
  # si hay castigo creíble.

  # Simplificación: verificar si el perfil de cooperación es Nash del juego de una etapa
  es_nash_puro(juego_repetido$juego_base, perfil_coop)
}

#' Simular trayectoria de pagos en un juego repetido finito
simular_repetido_finito <- function(juego_repetido, estrategia_j1, estrategia_j2) {
  # estrategia_j1, estrategia_j2: funciones que reciben el historial
  # y devuelven la acción (índice de estrategia)

  T <- juego_repetido$T
  juego_base <- juego_repetido$juego_base
  pagos <- pagos_juego_base(juego_base)

  historial <- list()
  pagos_trayectoria <- matrix(0, nrow = T, ncol = 2)

  for (t in seq_len(T)) {
    accion_j1 <- estrategia_j1(historial)
    accion_j2 <- estrategia_j2(historial)
    pagos_t <- c(
      pagos$A[accion_j1, accion_j2],
      pagos$B[accion_j1, accion_j2]
    )
    pagos_trayectoria[t, ] <- pagos_t
    historial[[t]] <- list(j1 = accion_j1, j2 = accion_j2)
  }

  list(
    pagos_trayectoria = pagos_trayectoria,
    pagos_totales = colSums(pagos_trayectoria * juego_repetido$delta^(0:(T - 1))),
    historial = historial
  )
}