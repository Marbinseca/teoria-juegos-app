# =============================================================================
# simplex_streamlines.R
# Visualización de dinámica de replicador en el simplex.
# Para 2 estrategias: 1D. Para 3 estrategias: 3D interactivo (plotly).
# =============================================================================

#' Graficar trayectoria de replicador para 2 estrategias
#' @param resultado list (de dinamica_replicador)
#' @param A matrix de pagos
#' @return objeto plotly
graficar_replicador_2d <- function(resultado, A = NULL) {
  df <- resultado$trayectoria
  n_estr <- ncol(df) - 1
  if (n_estr != 2) stop("graficar_replicador_2d requiere 2 estrategias")

  nombres <- names(df)[-1]

  # Trayectoria en el tiempo
  df_long <- data.frame(
    t = rep(df$t, 2),
    Estrategia = rep(nombres, each = nrow(df)),
    Frecuencia = c(df[[2]], df[[3]])
  )

  p <- plotly::plot_ly(
    data = df_long,
    x = ~t, y = ~Frecuencia, color = ~Estrategia,
    type = "scatter", mode = "lines",
    line = list(width = 2)
  ) %>%
    plotly::layout(
      title = "Dinámica de replicador",
      xaxis = list(title = "Tiempo"),
      yaxis = list(title = "Frecuencia", range = c(0, 1)),
      legend = list(orientation = "h", y = -0.2)
    )

  p
}

#' Graficar retrato de fase 2D (frecuencias vs frecuencias)
#' @param A matrix de pagos (2x2)
#' @param n_puntos número de puntos en la grilla
#' @return objeto plotly con campo vectorial
graficar_retrato_fase_2d <- function(A, n_puntos = 20) {
  # Grilla en el simplex 2D (x1 + x2 = 1)
  x1 <- seq(0, 1, length.out = n_puntos)
  df <- data.frame()
  for (p in x1) {
    x <- c(p, 1 - p)
    f <- as.vector(A %*% x)
    f_bar <- sum(x * f)
    dx <- x * (f - f_bar)
    df <- rbind(df, data.frame(x1 = p, dx1 = dx[1]))
  }

  # Línea de flujo: puntos donde dx1 = 0 (puntos fijos)
  puntos_fijos <- df[abs(df$dx1) < 0.05, ]

  p <- plotly::plot_ly(data = df, x = ~x1, y = ~dx1, type = "scatter", mode = "lines",
                       line = list(color = "#4A90E2")) %>%
    plotly::add_trace(x = c(0, 1), y = c(0, 0), type = "scatter", mode = "lines",
                      line = list(color = "gray", dash = "dash"), showlegend = FALSE)

  if (nrow(puntos_fijos) > 0) {
    p <- p %>% plotly::add_trace(
      data = puntos_fijos, x = ~x1, y = ~dx1, type = "scatter", mode = "markers",
      marker = list(size = 12, color = "red", symbol = "star"),
      name = "Punto fijo"
    )
  }

  p %>% plotly::layout(
    title = "Retrato de fase (2 estrategias)",
    xaxis = list(title = "Frecuencia estrategia 1 (x1)"),
    yaxis = list(title = "dx1/dt")
  )
}

#' Graficar trayectoria en el simplex 3D (3 estrategias)
#' @param resultado list (de dinamica_replicador con 3 estrategias)
#' @param A matrix de pagos (3x3)
#' @return objeto plotly 3D
graficar_replicador_3d <- function(resultado, A = NULL) {
  df <- resultado$trayectoria
  n_estr <- ncol(df) - 1
  if (n_estr != 3) stop("graficar_replicador_3d requiere 3 estrategias")

  # Coordenadas del tetraedro (simplex 3D)
  vertices <- data.frame(
    x = c(0, 1, 0.5),
    y = c(0, 0, sqrt(3)/2),
    z = c(0, 0, 0)
  )

  # Proyección de frecuencias (x1, x2, x3) con x1+x2+x3=1
  # a coordenadas en el plano z=0 (triángulo equilátero)
  proyectar <- function(x1, x2, x3) {
    # Coordenadas baricéntricas
    x <- x1 * vertices$x[1] + x2 * vertices$x[2] + x3 * vertices$x[3]
    y <- x1 * vertices$y[1] + x2 * vertices$y[2] + x3 * vertices$y[3]
    z <- 0
    list(x = x, y = y, z = z)
  }

  # Trayectoria
  coords <- lapply(seq_len(nrow(df)), function(i) {
    proyectar(df[i, 2], df[i, 3], df[i, 4])
  })
  xs <- sapply(coords, `[[`, "x")
  ys <- sapply(coords, `[[`, "y")
  zs <- sapply(coords, `[[`, "z")

  # Triángulo
  p <- plotly::plot_ly() %>%
    plotly::add_trace(
      x = c(vertices$x, vertices$x[1]),
      y = c(vertices$y, vertices$y[1]),
      z = c(vertices$z, vertices$z[1]),
      type = "scatter3d", mode = "lines",
      line = list(color = "black", width = 3),
      name = "Simplex"
    ) %>%
    plotly::add_trace(
      x = vertices$x, y = vertices$y, z = vertices$z,
      type = "scatter3d", mode = "markers+text",
      text = c("E1", "E2", "E3"),
      textposition = "top center",
      marker = list(size = 10, color = "blue"),
      name = "Estrategias"
    ) %>%
    plotly::add_trace(
      x = xs, y = ys, z = zs,
      type = "scatter3d", mode = "lines",
      line = list(color = "#D0021B", width = 4),
      name = "Trayectoria"
    ) %>%
    plotly::add_trace(
      x = xs[nrow(df)], y = ys[nrow(df)], z = zs[nrow(df)],
      type = "scatter3d", mode = "markers",
      marker = list(size = 15, color = "gold", symbol = "diamond"),
      name = "Estado final"
    ) %>%
    plotly::layout(
      title = "Simplex 3D: Dinámica de replicador",
      scene = list(
        xaxis = list(title = ""),
        yaxis = list(title = ""),
        zaxis = list(title = "")
      )
    )

  p
}

#' Campo vectorial en el simplex 3D (streamlines)
#' @param A matrix de pagos (3x3)
#' @param n_puntos número de puntos en la grilla
#' @return objeto plotly 3D con conos
graficar_streamlines_3d <- function(A, n_puntos = 10) {
  # Generar grilla en el simplex
  df <- data.frame()
  for (i in seq_len(n_puntos)) {
    for (j in seq_len(n_puntos)) {
      x1 <- (i - 1) / (n_puntos - 1)
      x2 <- (j - 1) / (n_puntos - 1)
      if (x1 + x2 > 1) next
      x3 <- 1 - x1 - x2
      x <- c(x1, x2, x3)
      f <- as.vector(A %*% x)
      f_bar <- sum(x * f)
      dx <- x * (f - f_bar)
      df <- rbind(df, data.frame(x1 = x1, x2 = x2, x3 = x3,
                                  dx1 = dx[1], dx2 = dx[2], dx3 = dx[3]))
    }
  }

  # Proyectar a 3D (usar x1, x2, x3 como coordenadas)
  plotly::plot_ly(
    data = df,
    x = ~x1, y = ~x2, z = ~x3,
    type = "scatter3d", mode = "markers",
    marker = list(size = 4, color = "#888888")
  ) %>%
    plotly::layout(
      title = "Simplex 3D: Puntos de flujo",
      scene = list(
        xaxis = list(title = "x1"),
        yaxis = list(title = "x2"),
        zaxis = list(title = "x3")
      )
    )
}