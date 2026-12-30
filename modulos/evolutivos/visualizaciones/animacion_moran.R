# =============================================================================
# animacion_moran.R
# Visualización del proceso de Moran.
# =============================================================================

#' Graficar trayectoria del proceso de Moran (2 estrategias)
#' @param resultado list (de simular_moran)
#' @param N tamaño de población
#' @return objeto plotly
graficar_moran <- function(resultado, N = 100) {
  df <- data.frame(
    paso = seq_along(resultado$trayectoria),
    individuos_tipo_1 = resultado$trayectoria,
    frecuencia = resultado$trayectoria / N
  )

  plotly::plot_ly(
    data = df,
    x = ~paso, y = ~frecuencia,
    type = "scatter", mode = "lines",
    line = list(color = "#4A90E2", width = 2)
  ) %>%
    plotly::layout(
      title = sprintf("Proceso de Moran (N = %d)", N),
      xaxis = list(title = "Paso"),
      yaxis = list(title = "Frecuencia tipo 1", range = c(0, 1))
    )
}

#' Graficar trayectoria multiestrategia del proceso de Moran
#' @param resultado list (de simular_moran_multiestrategia)
#' @param etiquetas character vector de etiquetas de estrategias
#' @return objeto plotly
graficar_moran_multiestrategia <- function(resultado, etiquetas = NULL) {
  tray <- resultado$trayectoria
  n_estr <- ncol(tray)
  if (is.null(etiquetas)) etiquetas <- paste0("E", seq_len(n_estr))

  df <- data.frame()
  for (j in seq_len(n_estr)) {
    df <- rbind(df, data.frame(
      paso = seq_len(nrow(tray)),
      Estrategia = etiquetas[j],
      Frecuencia = tray[, j] / rowSums(tray)
    ))
  }

  plotly::plot_ly(
    data = df,
    x = ~paso, y = ~Frecuencia, color = ~Estrategia,
    type = "scatter", mode = "lines",
    line = list(width = 2)
  ) %>%
    plotly::layout(
      title = "Proceso de Moran (multi-estrategia)",
      xaxis = list(title = "Paso"),
      yaxis = list(title = "Frecuencia", range = c(0, 1))
    )
}

#' Graficar probabilidad de fijación vs. tamaño de población
#' @param A matrix de pagos (2x2)
#' @param i_inicial número inicial de individuos
#' @param N_vals vector de tamaños de población
#' @param n_simulaciones número de simulaciones por N
#' @return objeto plotly
graficar_prob_fijacion <- function(A, i_inicial = 1,
                                    N_vals = c(10, 20, 50, 100, 200),
                                    n_simulaciones = 200) {
  df <- data.frame()
  for (N in N_vals) {
    prob <- probabilidad_fijacion(A, N = N, i_inicial = i_inicial,
                                   n_simulaciones = n_simulaciones)
    df <- rbind(df, data.frame(N = N, prob = prob))
  }

  plotly::plot_ly(
    data = df,
    x = ~N, y = ~prob,
    type = "scatter", mode = "lines+markers",
    line = list(color = "#D0021B"),
    marker = list(size = 10)
  ) %>%
    plotly::layout(
      title = "Probabilidad de fijación vs. tamaño de población",
      xaxis = list(title = "N (tamaño de población)"),
      yaxis = list(title = "Probabilidad de fijación")
    )
}