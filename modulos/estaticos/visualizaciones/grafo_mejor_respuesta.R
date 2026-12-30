# =============================================================================
# grafo_mejor_respuesta.R
# Grafo de mejor respuesta para juegos 2x2.
# Muestra las flechas de mejor respuesta y los equilibrios de Nash.
# =============================================================================

#' Graficar grafo de mejor respuesta
#' @param juego JuegoEstatico
#' @return objeto plotly
graficar_mejor_respuesta <- function(juego) {
  if (length(juego$jugadores) != 2) {
    stop("graficar_mejor_respuesta solo soporta 2 jugadores")
  }

  A <- juego$pagos[[1]]
  B <- juego$pagos[[2]]
  n <- nrow(A)
  m <- ncol(A)

  est_j1 <- juego$estrategias[[juego$jugadores[1]]]
  est_j2 <- juego$estrategias[[juego$jugadores[2]]]

  # Mejor respuesta de J1 a cada estrategia de J2
  br_j1 <- apply(A, 2, function(col) which.max(col))

  # Mejor respuesta de J2 a cada estrategia de J1
  br_j2 <- apply(B, 1, function(row) which.max(row))

  # Construir grafo con igraph
  if (!requireNamespace("igraph", quietly = TRUE)) {
    stop("Paquete 'igraph' requerido. Instala con install.packages('igraph')")
  }

  # Nodos: estrategias de J1 (filas) y J2 (columnas)
  nodos <- data.frame(
    name = c(paste0("J1_", est_j1), paste0("J2_", est_j2)),
    x = c(rep(0, n), rep(1, m)),
    y = c(seq(1, 0, length.out = n), seq(1, 0, length.out = m)),
    color = c(rep("blue", n), rep("red", m))
  )

  # Aristas: mejor respuesta
  aristas <- data.frame(
    from = c(paste0("J2_", est_j2[br_j1]), paste0("J1_", est_j1[br_j2])),
    to = c(paste0("J1_", est_j1), paste0("J2_", est_j2[br_j2]))
  )

  # Graficar con plotly (sin igraph para simplicidad)
  p <- plotly::plot_ly()

  # Nodos
  p <- p %>% plotly::add_trace(
    x = nodos$x, y = nodos$y,
    type = "scatter", mode = "markers+text",
    text = nodos$name,
    textposition = "top center",
    marker = list(size = 20, color = nodos$color),
    name = "Estrategias",
    hoverinfo = "text"
  )

  # Aristas (flechas)
  for (k in seq_len(nrow(aristas))) {
    from_idx <- which(nodos$name == aristas$from[k])
    to_idx <- which(nodos$name == aristas$to[k])
    if (length(from_idx) > 0 && length(to_idx) > 0) {
      p <- p %>% plotly::add_trace(
        x = c(nodos$x[from_idx], nodos$x[to_idx]),
        y = c(nodos$y[from_idx], nodos$y[to_idx]),
        type = "scatter", mode = "lines+markers",
        line = list(color = "gray", width = 2),
        marker = list(size = 0),
        showlegend = FALSE, hoverinfo = "skip"
      )
    }
  }

  # Resaltar Nash puros
  eqs <- nash_puro(juego)
  if (length(eqs) > 0) {
    for (eq in eqs) {
      x_nash <- c(nodos$x[which(nodos$name == paste0("J1_", eq$etiquetas[1]))],
                  nodos$x[which(nodos$name == paste0("J2_", eq$etiquetas[2]))])
      y_nash <- c(nodos$y[which(nodos$name == paste0("J1_", eq$etiquetas[1]))],
                  nodos$y[which(nodos$name == paste0("J2_", eq$etiquetas[2]))])
      p <- p %>% plotly::add_trace(
        x = x_nash, y = y_nash,
        type = "scatter", mode = "lines",
        line = list(color = "gold", width = 4),
        showlegend = FALSE, hoverinfo = "skip"
      )
    }
  }

  p %>% plotly::layout(
    title = "Grafo de Mejor Respuesta",
    xaxis = list(title = "", showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE),
    yaxis = list(title = "", showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE),
    showlegend = FALSE
  )
}

#' Graficar matriz de mejor respuesta (alternativa con ggplot2)
graficar_mejor_respuesta_ggplot <- function(juego) {
  A <- juego$pagos[[1]]
  B <- juego$pagos[[2]]
  n <- nrow(A)
  m <- ncol(A)

  df <- expand.grid(i = 1:n, j = 1:m)
  df$br_j1 <- apply(df, 1, function(r) which.max(A[r["j"], ]))
  df$br_j2 <- apply(df, 1, function(r) which.max(B[, r["i"]]))

  ggplot2::ggplot(df, ggplot2::aes(x = j, y = i)) +
    ggplot2::geom_tile(fill = "white", color = "gray") +
    ggplot2::geom_text(ggplot2::aes(label = paste0("BR1:", br_j1, "\nBR2:", br_j2))) +
    ggplot2::labs(title = "Mejor Respuesta", x = "J2", y = "J1") +
    ggplot2::theme_minimal()
}