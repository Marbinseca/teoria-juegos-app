# =============================================================================
# region_cooperacion.R
# Visualización de la región de pagos sostenibles (Folk Theorem).
# =============================================================================

#' Graficar región de pagos factibles y sostenibles
#' @param juego_base JuegoEstatico
#' @param delta factor de descuento
#' @return objeto plotly
graficar_region_cooperacion <- function(juego_base, delta = 0.9) {
  factibles <- pagos_factibles(juego_base)
  mm <- pago_minmax(juego_base)
  folk <- folk_theorem(juego_base, delta)

  # Puntos factibles (pagos puros)
  df_puntos <- factibles$puntos
  df_puntos$tipo <- "Pago puro"

  # Vértices de la envolvente convexa
  df_vert <- factibles$vertices
  df_vert$tipo <- "Vértice"

  # Puntos sostenibles (que dominan minmax)
  df_sost <- folk$vertices_sostenibles
  df_sost$tipo <- "Sostenible"

  p <- plotly::plot_ly() %>%
    # Envolvente convexa (polígono)
    plotly::add_trace(
      x = c(df_vert$u1, df_vert$u1[1]),
      y = c(df_vert$u2, df_vert$u2[1]),
      type = "scatter", mode = "lines",
      line = list(color = "#4A90E2", width = 2, dash = "dash"),
      name = "Envolvente convexa",
      fill = "toself",
      fillcolor = "rgba(74, 144, 226, 0.1)"
    ) %>%
    # Puntos factibles
    plotly::add_trace(
      data = df_puntos,
      x = ~u1, y = ~u2,
      type = "scatter", mode = "markers+text",
      text = ~sprintf("(%g,%g)", u1, u2),
      textposition = "top center",
      marker = list(size = 10, color = "#888888"),
      name = "Pagos puros"
    ) %>%
    # Puntos sostenibles
    plotly::add_trace(
      data = df_sost,
      x = ~u1, y = ~u2,
      type = "scatter", mode = "markers",
      marker = list(size = 14, color = "#7ED321", symbol = "star"),
      name = "Sostenibles (Folk)"
    ) %>%
    # Líneas de minmax
    plotly::add_trace(
      x = c(mm[1], mm[1]), y = c(min(df_puntos$u2) - 1, max(df_puntos$u2) + 1),
      type = "scatter", mode = "lines",
      line = list(color = "#D0021B", width = 2, dash = "dot"),
      name = sprintf("Minmax J1 = %.2f", mm[1])
    ) %>%
    plotly::add_trace(
      x = c(min(df_puntos$u1) - 1, max(df_puntos$u1) + 1), y = c(mm[2], mm[2]),
      type = "scatter", mode = "lines",
      line = list(color = "#F5A623", width = 2, dash = "dot"),
      name = sprintf("Minmax J2 = %.2f", mm[2])
    ) %>%
    plotly::layout(
      title = sprintf("Región de pagos sostenibles (δ = %.2f)", delta),
      xaxis = list(title = "Pago J1 (u1)"),
      yaxis = list(title = "Pago J2 (u2)"),
      legend = list(orientation = "h", y = -0.2)
    )

  p
}

#' Graficar δ crítico vs. pagos de cooperación
#' @param juego_base JuegoEstatico
#' @param perfiles_coop lista de perfiles de cooperación a evaluar
graficar_delta_critico <- function(juego_base, perfiles_coop = NULL) {
  if (is.null(perfiles_coop)) {
    # Evaluar todos los perfiles puros como candidatos a cooperación
    n <- nrow(juego_base$pagos[[1]])
    m <- ncol(juego_base$pagos[[1]])
    perfiles_coop <- list()
    for (i in seq_len(n)) {
      for (j in seq_len(m)) {
        perfiles_coop[[length(perfiles_coop) + 1]] <- c(i, j)
      }
    }
  }

  # Encontrar el peor castigo posible (min de cada matriz)
  A <- juego_base$pagos[[1]]
  B <- juego_base$pagos[[2]]
  peor_j1 <- which(A == min(A), arr.ind = TRUE)[1, ]
  peor_j2 <- which(B == min(B), arr.ind = TRUE)[1, ]

  df <- data.frame()
  for (pc in perfiles_coop) {
    res1 <- tryCatch(delta_critico_grim(juego_base, pc, peor_j1),
                     error = function(e) NULL)
    res2 <- tryCatch(delta_critico_grim(juego_base, pc, peor_j2),
                     error = function(e) NULL)
    dc <- min(c(res1$delta_critico, res2$delta_critico), na.rm = TRUE)
    u <- c(A[pc[1], pc[2]], B[pc[1], pc[2]])
    df <- rbind(df, data.frame(
      perfil = paste0("(", pc[1], ",", pc[2], ")"),
      delta_critico = dc,
      u1 = u[1], u2 = u[2],
      suma_pagos = sum(u),
      stringsAsFactors = FALSE
    ))
  }

  plotly::plot_ly(
    data = df,
    x = ~perfil, y = ~delta_critico,
    type = "bar",
    text = ~sprintf("%.3f", delta_critico),
    textposition = "outside",
    marker = list(color = ~suma_pagos, colorscale = "Viridis")
  ) %>%
    plotly::layout(
      title = "δ crítico por perfil de cooperación",
      xaxis = list(title = "Perfil"),
      yaxis = list(title = "δ crítico", range = c(0, 1))
    )
}