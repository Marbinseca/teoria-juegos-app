# =============================================================================
# trayectorias.R
# Visualización de trayectorias de pagos en juegos repetidos.
# =============================================================================

#' Graficar trayectoria de pagos por período
#' @param pagos_trayectoria matrix T x 2 (pagos por período para J1 y J2)
#' @param delta factor de descuento (para pagos descontados)
#' @return objeto plotly
graficar_trayectoria_pagos <- function(pagos_trayectoria, delta = NULL) {
  T <- nrow(pagos_trayectoria)
  df <- data.frame(
    Periodo = rep(seq_len(T), 2),
    Jugador = rep(c("J1", "J2"), each = T),
    Pago = c(pagos_trayectoria[, 1], pagos_trayectoria[, 2])
  )

  p <- plotly::plot_ly(
    data = df,
    x = ~Periodo, y = ~Pago, color = ~Jugador,
    type = "scatter", mode = "lines+markers",
    line = list(width = 2),
    marker = list(size = 6)
  ) %>%
    plotly::layout(
      title = "Trayectoria de pagos por período",
      xaxis = list(title = "Período", dtick = 1),
      yaxis = list(title = "Pago"),
      legend = list(orientation = "h", y = -0.2)
    )

  if (!is.null(delta)) {
    # Añadir pagos descontados acumulados
    desc <- pagos_trayectoria * matrix(delta^(0:(T - 1)), nrow = T, ncol = 2)
    acum <- apply(desc, 2, cumsum)
    df_acum <- data.frame(
      Periodo = rep(seq_len(T), 2),
      Jugador = rep(c("J1", "J2"), each = T),
      Pago = c(acum[, 1], acum[, 2])
    )
    p <- p %>% plotly::add_trace(
      data = df_acum,
      x = ~Periodo, y = ~Pago, color = ~Jugador,
      type = "scatter", mode = "lines",
      line = list(dash = "dash"),
      name = ~paste0(Jugador, " (descontado)"),
      showlegend = TRUE
    )
  }

  p
}

#' Graficar trayectoria de acciones (estrategias jugadas)
#' @param historial list de acciones por período (de simular_repetido_finito)
#' @param etiquetas_j1 character vector de etiquetas de estrategias de J1
#' @param etiquetas_j2 character vector de etiquetas de estrategias de J2
graficar_trayectoria_acciones <- function(historial, etiquetas_j1, etiquetas_j2) {
  T <- length(historial)
  df <- data.frame(
    Periodo = rep(seq_len(T), 2),
    Jugador = rep(c("J1", "J2"), each = T),
    Accion = c(
      vapply(historial, function(h) etiquetas_j1[h$j1], character(1)),
      vapply(historial, function(h) etiquetas_j2[h$j2], character(1))
    )
  )

  plotly::plot_ly(
    data = df,
    x = ~Periodo, y = ~Accion, color = ~Jugador,
    type = "scatter", mode = "markers+lines",
    marker = list(size = 12)
  ) %>%
    plotly::layout(
      title = "Trayectoria de acciones",
      xaxis = list(title = "Período", dtick = 1),
      yaxis = list(title = "Acción")
    )
}