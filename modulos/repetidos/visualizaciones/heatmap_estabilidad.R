# =============================================================================
# heatmap_estabilidad.R
# Heatmap de estabilidad de cooperación según δ y horizonte.
# =============================================================================

#' Heatmap de sostenibilidad de cooperación
#' @param juego_base JuegoEstatico
#' @param perfil_coop integer vector
#' @param deltas numeric vector de valores de δ
#' @param horizontes numeric vector de horizontes (T) o "infinito"
#' @return objeto plotly
heatmap_estabilidad <- function(juego_base, perfil_coop,
                                 deltas = seq(0.1, 0.99, length.out = 20),
                                 horizontes = c(2, 5, 10, 20, 50, Inf)) {
  # Para cada δ y T, verificar si la cooperación es sostenible
  # (en horizonte infinito: δ >= δ crítico; en finito: no sostenible
  #  excepto en el último período por inducción)

  res_grim <- tryCatch(
    delta_critico_grim(juego_base, perfil_coop, perfil_coop),
    error = function(e) NULL
  )
  delta_crit <- if (!is.null(res_grim)) res_grim$delta_critico else NA

  # Matriz de estabilidad
  matriz <- matrix(0, nrow = length(horizontes), ncol = length(deltas))
  for (i in seq_along(horizontes)) {
    for (j in seq_along(deltas)) {
      T <- horizontes[i]
      delta <- deltas[j]
      if (is.infinite(T)) {
        matriz[i, j] <- if (!is.na(delta_crit) && delta >= delta_crit) 1 else 0
      } else {
        # Horizonte finito: cooperación no sostenible por inducción
        matriz[i, j] <- 0
      }
    }
  }

  etiquetas_T <- ifelse(is.infinite(horizontes), "∞", as.character(horizontes))

  plotly::plot_ly(
    x = deltas, y = etiquetas_T,
    z = matriz,
    type = "heatmap",
    colorscale = list(c(0, "#F5F5F5"), c(1, "#7ED321")),
    showscale = FALSE,
    text = ifelse(matriz == 1, "Sostenible", "No"),
    texttemplate = "%{text}",
    textfont = list(size = 10),
    hovertemplate = paste0(
      "δ: %{x:.2f}<br>",
      "T: %{y}<br>",
      "Estado: %{text}<br>",
      "<extra></extra>"
    )
  ) %>%
    plotly::layout(
      title = "Estabilidad de la cooperación",
      xaxis = list(title = "Factor de descuento δ"),
      yaxis = list(title = "Horizonte T")
    )
}

#' Graficar convergencia de pagos descontados vs. horizonte
graficar_convergencia <- function(pagos_periodo, delta = 0.9, T_max = 50) {
  # Pagos descontados acumulados hasta T
  T_vals <- 1:T_max
  pagos_descontados <- vapply(T_vals, function(T) {
    sum(pagos_periodo * delta^(0:(T - 1)))
  }, numeric(1))

  df <- data.frame(
    T = T_vals,
    Pago_descontado = pagos_descontados,
    Limite = pagos_periodo / (1 - delta)
  )

  plotly::plot_ly(
    data = df,
    x = ~T, y = ~Pago_descontado,
    type = "scatter", mode = "lines+markers",
    name = "Pago descontado"
  ) %>%
    plotly::add_trace(
      x = ~T, y = ~Limite,
      type = "scatter", mode = "lines",
      line = list(dash = "dash", color = "red"),
      name = "Límite (δ → 1)"
    ) %>%
    plotly::layout(
      title = "Convergencia del pago descontado",
      xaxis = list(title = "Horizonte T"),
      yaxis = list(title = "Pago descontado")
    )
}