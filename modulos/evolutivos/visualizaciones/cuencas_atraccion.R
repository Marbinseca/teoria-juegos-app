# =============================================================================
# cuencas_atraccion.R
# Mapa de cuencas de atracción en el simplex.
# =============================================================================

#' Graficar cuencas de atracción en el simplex (para 2 estrategias)
#' @param A matrix de pagos
#' @param n_puntos número de puntos en la grilla
#' @param n_pasos pasos de simulación por punto
#' @return objeto plotly
graficar_cuencas_2d <- function(A, n_puntos = 50, n_pasos = 1000) {
  # Para cada punto inicial en [0,1], simular y ver a qué punto fijo converge
  # Puntos fijos: 0 (estrategia 2 fijada), 1 (estrategia 1 fijada),
  # o el punto fijo interior (si existe)

  x1_vals <- seq(0, 1, length.out = n_puntos)
  df <- data.frame()
  for (p in x1_vals) {
    x <- c(p, 1 - p)
    # Simular
    for (t in seq_len(n_pasos)) {
      f <- as.vector(A %*% x)
      f_bar <- sum(x * f)
      dx <- x * (f - f_bar)
      x <- x + 0.01 * dx
      x <- x / sum(x)  # normalizar
      if (x[1] < 0.001) x <- c(0, 1)
      if (x[1] > 0.999) x <- c(1, 0)
    }
    df <- rbind(df, data.frame(x1_inicial = p, x1_final = x[1]))
  }

  plotly::plot_ly(
    data = df,
    x = ~x1_inicial, y = ~x1_final,
    type = "scatter", mode = "markers",
    marker = list(size = 8, color = ~x1_final,
                  colorscale = "Viridis")
  ) %>%
    plotly::layout(
      title = "Cuencas de atracción (2 estrategias)",
      xaxis = list(title = "Frecuencia inicial x1"),
      yaxis = list(title = "Frecuencia final x1", range = c(0, 1))
    )
}

#' Graficar cuencas de atracción en el simplex 3D (3 estrategias)
#' @param A matrix de pagos (3x3)
#' @param n_puntos número de puntos en la grilla
#' @return objeto plotly 3D
graficar_cuencas_3d <- function(A, n_puntos = 15) {
  df <- data.frame()
  for (i in seq_len(n_puntos)) {
    for (j in seq_len(n_puntos)) {
      x1 <- (i - 1) / (n_puntos - 1)
      x2 <- (j - 1) / (n_puntos - 1)
      if (x1 + x2 > 1) next
      x3 <- 1 - x1 - x2
      x <- c(x1, x2, x3)
      # Simular
      for (t in 1:500) {
        f <- as.vector(A %*% x)
        f_bar <- sum(x * f)
        dx <- x * (f - f_bar)
        x <- x + 0.01 * dx
        x <- x / sum(x)
      }
      # Clasificar: qué estrategia domina
      dominante <- which.max(x)
      df <- rbind(df, data.frame(
        x1 = x1, x2 = x2, x3 = x3,
        dominante = factor(dominante)
      ))
    }
  }

  plotly::plot_ly(
    data = df,
    x = ~x1, y = ~x2, z = ~x3,
    color = ~dominante,
    type = "scatter3d", mode = "markers",
    marker = list(size = 5),
    colors = c("#D0021B", "#4A90E2", "#7ED321")
  ) %>%
    plotly::layout(
      title = "Cuencas de atracción (3 estrategias)",
      scene = list(
        xaxis = list(title = "x1"),
        yaxis = list(title = "x2"),
        zaxis = list(title = "x3")
      )
    )
}