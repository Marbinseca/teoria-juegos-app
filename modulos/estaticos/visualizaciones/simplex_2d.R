# =============================================================================
# simplex_2d.R
# Simplex 2D para estrategias mixtas de juegos 2x2.
# Muestra el triángulo de estrategias mixtas y el equilibrio de Nash.
# =============================================================================

#' Graficar simplex 2D para un juego 2x2
#' @param juego JuegoEstatico 2x2
#' @return objeto plotly
graficar_simplex_2d <- function(juego) {
  if (length(juego$jugadores) != 2) {
    stop("graficar_simplex_2d solo soporta 2 jugadores")
  }

  A <- juego$pagos[[1]]
  B <- juego$pagos[[2]]

  # Coordenadas del triángulo simplex para J1 (p, 1-p)
  # En el plano: x = p, y = 1-p, pero proyectamos a 2D
  # Triángulo: (0,1), (1,0), (0.5, 0.5) — usamos (p, q) en [0,1]^2
  # Representación: eje x = p (probabilidad de estrategia 1 de J1)
  #                  eje y = q (probabilidad de estrategia 1 de J2)

  # Curvas de indiferencia de J1: pagos esperados de sus estrategias
  # u1(s1, q) = q*A[1,1] + (1-q)*A[1,2]
  # u1(s2, q) = q*A[2,1] + (1-q)*A[2,2]
  # J1 está indiferente cuando u1(s1, q) = u1(s2, q)
  # Resolviendo: q* = (A[2,2] - A[1,2]) / (A[1,1] - A[1,2] - A[2,1] + A[2,2])

  # Igual para J2
  # u2(p, s1) = p*B[1,1] + (1-p)*B[2,1]
  # u2(p, s2) = p*B[1,2] + (1-p)*B[2,2]
  # p* = (B[2,2] - B[2,1]) / (B[1,1] - B[2,1] - B[1,2] + B[2,2])

  denom_q <- A[1,1] - A[1,2] - A[2,1] + A[2,2]
  denom_p <- B[1,1] - B[2,1] - B[1,2] + B[2,2]

  q_estrella <- if (abs(denom_q) > 1e-12) (A[2,2] - A[1,2]) / denom_q else NA
  p_estrella <- if (abs(denom_p) > 1e-12) (B[2,2] - B[2,1]) / denom_p else NA

  # Crear grid para curvas de indiferencia
  q_vals <- seq(0, 1, length.out = 50)
  u1_s1 <- q_vals * A[1,1] + (1 - q_vals) * A[1,2]
  u1_s2 <- q_vals * A[2,1] + (1 - q_vals) * A[2,2]

  p_vals <- seq(0, 1, length.out = 50)
  u2_s1 <- p_vals * B[1,1] + (1 - p_vals) * B[2,1]
  u2_s2 <- p_vals * B[1,2] + (1 - p_vals) * B[2,2]

  # Graficar
  p <- plotly::plot_ly() %>%
    plotly::add_trace(
      x = q_vals, y = u1_s1,
      type = "scatter", mode = "lines",
      name = paste0("J1: ", juego$estrategias[[juego$jugadores[1]]][1]),
      line = list(color = "blue", width = 2)
    ) %>%
    plotly::add_trace(
      x = q_vals, y = u1_s2,
      type = "scatter", mode = "lines",
      name = paste0("J1: ", juego$estrategias[[juego$jugadores[1]]][2]),
      line = list(color = "red", width = 2, dash = "dash")
    ) %>%
    plotly::add_trace(
      x = p_vals, y = u2_s1,
      type = "scatter", mode = "lines",
      name = paste0("J2: ", juego$estrategias[[juego$jugadores[2]]][1]),
      line = list(color = "green", width = 2)
    ) %>%
    plotly::add_trace(
      x = p_vals, y = u2_s2,
      type = "scatter", mode = "lines",
      name = paste0("J2: ", juego$estrategias[[juego$jugadores[2]]][2]),
      line = list(color = "orange", width = 2, dash = "dash")
    )

  # Añadir punto de equilibrio si existe
  if (!is.na(p_estrella) && !is.na(q_estrella) &&
      p_estrella >= 0 && p_estrella <= 1 &&
      q_estrella >= 0 && q_estrella <= 1) {
    p <- p %>% plotly::add_trace(
      x = c(q_estrella), y = c(p_estrella),
      type = "scatter", mode = "markers",
      name = "Nash mixto",
      marker = list(size = 15, color = "gold", symbol = "star",
                    line = list(color = "black", width = 1))
    )
  }

  p <- p %>% plotly::layout(
    title = "Simplex 2D: Estrategias Mixtas",
    xaxis = list(title = "Probabilidad de estrategia 1 de J2 (q)", range = c(0, 1)),
    yaxis = list(title = "Probabilidad de estrategia 1 de J1 (p)", range = c(0, 1)),
    legend = list(orientation = "h", y = -0.2)
  )

  p
}

#' Graficar triángulo simplex 2D (representación alternativa)
graficar_triangulo_simplex <- function(juego) {
  # Triángulo con vértices en (0,0), (1,0), (0.5, sqrt(3)/2)
  # Representa estrategias mixtas de J1
  verts <- data.frame(
    x = c(0, 1, 0.5, 0),
    y = c(0, 0, sqrt(3)/2, 0)
  )

  # Nash mixto
  A <- juego$pagos[[1]]
  B <- juego$pagos[[2]]
  denom_p <- A[1,1] - A[1,2] - A[2,1] + A[2,2]
  denom_q <- B[1,1] - B[2,1] - B[1,2] + B[2,2]
  p_est <- if (abs(denom_p) > 1e-12) (A[2,2] - A[2,1]) / denom_p else NA
  q_est <- if (abs(denom_q) > 1e-12) (B[2,2] - B[1,2]) / denom_q else NA

  p <- plotly::plot_ly() %>%
    plotly::add_trace(
      x = verts$x, y = verts$y,
      type = "scatter", mode = "lines",
      line = list(color = "black", width = 2),
      name = "Simplex"
    )

  if (!is.na(p_est) && p_est >= 0 && p_est <= 1) {
    # Coordenadas del punto en el triángulo
    # p_est: prob de estrategia 1, 1-p_est: prob de estrategia 2
    x_pt <- p_est * 1 + (1 - p_est) * 0.5
    y_pt <- (1 - p_est) * sqrt(3)/2
    p <- p %>% plotly::add_trace(
      x = c(x_pt), y = c(y_pt),
      type = "scatter", mode = "markers",
      name = "Nash",
      marker = list(size = 15, color = "gold", symbol = "star")
    )
  }

  p %>% plotly::layout(
    title = "Triángulo Simplex",
    xaxis = list(title = "", range = c(-0.1, 1.1)),
    yaxis = list(title = "", range = c(-0.1, 1)),
    showlegend = FALSE
  )
}