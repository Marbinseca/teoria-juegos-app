# =============================================================================
# matriz_pagos.R
# Visualización de la matriz de pagos como tabla coloreada (heatmap).
# =============================================================================

#' Crear matriz de pagos coloreada con plotly
#' @param juego JuegoEstatico (2 jugadores)
#' @param resaltar_nash logical (resaltar celdas de Nash puro)
#' @return objeto plotly
graficar_matriz_pagos <- function(juego, resaltar_nash = TRUE) {
  if (length(juego$jugadores) != 2) {
    stop("graficar_matriz_pagos solo soporta 2 jugadores")
  }

  A <- juego$pagos[[1]]
  B <- juego$pagos[[2]]
  n <- nrow(A)
  m <- ncol(A)

  est_j1 <- juego$estrategias[[juego$jugadores[1]]]
  est_j2 <- juego$estrategias[[juego$jugadores[2]]]

  # Construir matriz de texto con pares (u1, u2)
  texto <- matrix("", n, m)
  for (i in seq_len(n)) {
    for (j in seq_len(m)) {
      texto[i, j] <- sprintf("(%g, %g)", A[i, j], B[i, j])
    }
  }

  # Colores según pago de J1
  colores <- A

  # Detectar Nash puros si se pide
  celdas_nash <- matrix(FALSE, n, m)
  if (resaltar_nash) {
    eqs <- nash_puro(juego)
    for (eq in eqs) {
      celdas_nash[eq$perfil[1], eq$perfil[2]] <- TRUE
    }
  }

  # Construir heatmap con plotly
  p <- plotly::plot_ly(
    x = est_j2,
    y = est_j1,
    z = colores,
    type = "heatmap",
    text = texto,
    texttemplate = "%{text}",
    textfont = list(size = 16, color = "black"),
    colorscale = "Blues",
    showscale = FALSE,
    hovertemplate = paste0(
      "J1: %{y}<br>",
      "J2: %{x}<br>",
      "Pagos: %{text}<br>",
      "<extra></extra>"
    )
  )

  # Añadir marcadores de Nash
  if (resaltar_nash && any(celdas_nash)) {
    idx <- which(celdas_nash, arr.ind = TRUE)
    p <- p %>% plotly::add_trace(
      x = est_j2[idx[, 2]],
      y = est_j1[idx[, 1]],
      type = "scatter",
      mode = "markers",
      marker = list(
        symbol = "star",
        size = 20,
        color = "gold",
        line = list(color = "black", width = 1)
      ),
      name = "Nash puro",
      hoverinfo = "skip"
    )
  }

  p <- p %>% plotly::layout(
    title = "Matriz de Pagos",
    xaxis = list(title = juego$jugadores[2], side = "top"),
    yaxis = list(title = juego$jugadores[1], autorange = "reversed"),
    margin = list(l = 80, r = 20, t = 80, b = 40)
  )

  p
}

#' Crear tabla HTML de matriz de pagos (para mostrar en UI)
tabla_matriz_pagos <- function(juego) {
  if (length(juego$jugadores) != 2) {
    return(tags$div("Solo se soportan 2 jugadores por ahora"))
  }

  A <- juego$pagos[[1]]
  B <- juego$pagos[[2]]
  n <- nrow(A)
  m <- ncol(A)
  est_j1 <- juego$estrategias[[juego$jugadores[1]]]
  est_j2 <- juego$estrategias[[juego$jugadores[2]]]

  filas <- lapply(seq_len(n), function(i) {
    celdas <- lapply(seq_len(m), function(j) {
      tags$td(sprintf("(%g, %g)", A[i, j], B[i, j]),
              style = "text-align: center; padding: 8px;")
    })
    tags$tr(tags$th(est_j1[i]), celdas)
  })

  tags$table(
    class = "table table-bordered",
    tags$thead(
      tags$tr(
        tags$th(""),
        lapply(est_j2, function(e) tags$th(e, style = "text-align: center;"))
      )
    ),
    tags$tbody(filas)
  )
}