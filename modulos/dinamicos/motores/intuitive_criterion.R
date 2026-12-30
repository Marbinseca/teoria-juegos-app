# =============================================================================
# intuitive_criterion.R
# Intuitive Criterion (Cho-Kreps, 1987) para juegos de señalización.
# =============================================================================

#' Aplicar Intuitive Criterion a un PBE
#' @param juego_senalizacion list
#' @param pbe list con estrategia_emisor, estrategia_receptor, creencias
#' @return list con PBE refinado o eliminado
intuitive_criterion <- function(juego_senalizacion, pbe) {
  # Para cada tipo y cada mensaje, calcular:
  # - payoff de equilibrio del tipo
  # - payoff máximo que el tipo podría obtener con ese mensaje,
  #   asumiendo la mejor respuesta posible del receptor
  #
  # Si el payoff de equilibrio es estrictamente mayor que el payoff máximo
  # de la desviación, el mensaje es eliminado para ese tipo.
  #
  # Si un mensaje es eliminado para todos los tipos, se elimina del juego.

  tipos <- juego_senalizacion$tipos
  mensajes <- juego_senalizacion$mensajes
  acciones <- juego_senalizacion$acciones_receptor

  # Payoff de equilibrio de cada tipo
  payoff_eq <- sapply(tipos, function(t) {
    m <- pbe$estrategia_emisor[[t]]
    a <- pbe$estrategia_receptor[[m]]
    juego_senalizacion$pagos_emisor(t, m, a)
  })

  # Para cada mensaje, calcular el payoff máximo que cada tipo podría obtener
  # si el receptor responde de la mejor manera posible para ese tipo
  mensajes_eliminados <- character()

  for (m in mensajes) {
    # ¿Algún tipo podría beneficiarse de m?
    # Para cada tipo t, calcular max_a pagos_emisor(t, m, a)
    # Si para todos los tipos, payoff_eq[t] > max_a pagos_emisor(t, m, a),
    # entonces m es eliminado (nadie querría desviarse a m).
    beneficios <- sapply(tipos, function(t) {
      max_pago_m <- max(sapply(acciones, function(a) {
        juego_senalizacion$pagos_emisor(t, m, a)
      }))
      payoff_eq[t] - max_pago_m
    })

    # Si para todos los tipos, el payoff de equilibrio es estrictamente mayor
    # que el máximo payoff posible con m, entonces m es eliminado
    if (all(beneficios > 1e-10)) {
      mensajes_eliminados <- c(mensajes_eliminados, m)
    }
  }

  list(
    pbe = pbe,
    mensajes_eliminados = mensajes_eliminados,
    sobrevive = length(mensajes_eliminados) < length(mensajes),
    payoff_eq = payoff_eq
  )
}

#' Aplicar Intuitive Criterion iterativamente
intuitive_criterion_iterativo <- function(juego_senalizacion, pbe, max_iter = 100) {
  actual <- pbe
  mensajes_activos <- juego_senalizacion$mensajes

  for (iter in seq_len(max_iter)) {
    juego_reducido <- juego_senalizacion
    juego_reducido$mensajes <- mensajes_activos

    res <- intuitive_criterion(juego_reducido, actual)
    if (length(res$mensajes_eliminados) == 0) break

    mensajes_activos <- setdiff(mensajes_activos, res$mensajes_eliminados)
    if (length(mensajes_activos) == 0) break
  }

  list(
    pbe = actual,
    mensajes_sobrevivientes = mensajes_activos,
    n_eliminados = length(juego_senalizacion$mensajes) - length(mensajes_activos)
  )
}