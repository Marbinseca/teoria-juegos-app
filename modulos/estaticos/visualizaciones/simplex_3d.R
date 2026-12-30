# =============================================================================
# simplex_3d.R
# Simplex 3D para estrategias mixtas de juegos con 3 estrategias.
# Muestra el tetraedro de estrategias mixtas y puntos de equilibrio.
# =============================================================================

#' Graficar simplex 3D para un juego con 3 estrategias por jugador
#' @param juego JuegoEstatico con 3 estrategias por jugador
#' @return objeto plotly 3D
graficar_simplex_3d <- function(juego) {
  if (length(juego$jugadores) != 2) {
    stop("graficar_simplex_3d solo soporta 2 jugadores")
  }

  n <- length(juego$estrategias[[juego$jugadores[1]]])
  m <- length(juego$estrategias[[juego$jugadores[2]]])

  if (n != 3 || m != 3) {
    stop("graficar_simplex_3d requiere 3 estrategias por jugador")
  }

  # Coordenadas del tetraedro (simplex 3D)
  # Vértices: (0,0,0), (1,0,0), (0.5, sqrt(3)/2, 0), (0.5, sqrt(3)/6, sqrt(6)/3)
  # Simplificación: usar tetraedro estándar
  vertices <- data.frame(
    x = c(0, 1, 0.5, 0.5),
    y = c(0, 0, sqrt(3)/2, sqrt(3)/6),
    z = c(0, 0, 0, sqrt(6)/3),
    etiqueta = juego$estrategias[[juego$jugadores[1]]]
  )

  # Aristas del tetraedro
  aristas <- data.frame(
    x0 = vertices$x[c(1,1,1,2,2,3)],
    y0 = vertices$y[c(1,1,1,2,2,3)],
    z0 = vertices$z[c(1,1,1,2,2,3)],
    x1 = vertices$x[c(2,3,4,3,4,4)],
    y1 = vertices$y[c(2,3,4,3,4,4)],
    z1 = vertices$z[c(2,3,4,3,4,4)]
  )

  p <- plotly::plot_ly()

  # Añadir aristas
  for (k in seq_len(nrow(aristas))) {
    p <- p %>% plotly::add_trace(
      x = c(aristas$x0[k], aristas$x1[k]),
      y = c(aristas$y0[k], aristas$y1[k]),
      z = c(aristas$z0[k], aristas$z1[k]),
      type = "scatter3d", mode = "lines",
      line = list(color = "gray", width = 3),
      showlegend = FALSE, hoverinfo = "skip"
    )
  }

  # Añadir vértices con etiquetas
  p <- p %>% plotly::add_trace(
    x = vertices$x, y = vertices$y, z = vertices$z,
    type = "scatter3d", mode = "markers+text",
    text = vertices$etiqueta,
    textposition = "top center",
    marker = list(size = 10, color = "blue"),
    name = "Estrategias puras"
  )

  # Añadir Nash mixto si existe
  eqs_mixtos <- nash_mixto(juego)
  for (eq in eqs_mixtos) {
    if (length(eq$sigma_j1) == 3) {
      # Coordenadas del punto en el tetraedro
      coords <- mezclar_simplex(eq$sigma_j1, vertices)
      p <- p %>% plotly::add_trace(
        x = c(coords$x), y = c(coords$y), z = c(coords$z),
        type = "scatter3d", mode = "markers",
        marker = list(size = 15, color = "gold", symbol = "diamond"),
        name = "Nash mixto"
      )
    }
  }

  p %>% plotly::layout(
    title = "Simplex 3D: Estrategias Mixtas",
    scene = list(
      xaxis = list(title = ""),
      yaxis = list(title = ""),
      zaxis = list(title = ""),
      camera = list(eye = list(x = 1.5, y = 1.5, z = 1.5))
    )
  )
}

#' Calcular coordenadas de un punto en el tetraedro dado un vector de probabilidades
mezclar_simplex <- function(prob, vertices) {
  # prob: vector de 3 probabilidades
  # vertices: data.frame con x, y, z
  x <- sum(prob * vertices$x)
  y <- sum(prob * vertices$y)
  z <- sum(prob * vertices$z)
  list(x = x, y = y, z = z)
}