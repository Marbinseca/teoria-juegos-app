# =============================================================================
# creencias.R
# Visualización de creencias en juegos de señalización (PBE).
# =============================================================================

#' Graficar creencias del receptor para cada mensaje
#' @param juego_senalizacion list (de nuevo_juego_senalizacion)
#' @param pbe list con creencias
#' @return objeto plotly
graficar_creencias <- function(juego_senalizacion, pbe) {
  tipos <- juego_senalizacion$tipos
  mensajes <- juego_senalizacion$mensajes

  # Construir data.frame de creencias
  df <- data.frame()
  for (m in mensajes) {
    creencia <- pbe$creencias[[m]]
    if (is.null(creencia)) creencia <- rep(1/length(tipos), length(tipos))
    for (k in seq_along(tipos)) {
      df <- rbind(df, data.frame(
        Mensaje = m,
        Tipo = tipos[k],
        Creencia = creencia[k],
        stringsAsFactors = FALSE
      ))
    }
  }

  plotly::plot_ly(
    data = df,
    x = ~Mensaje, y = ~Creencia, color = ~Tipo,
    type = "bar",
    text = ~sprintf("%.2f", Creencia),
    textposition = "inside"
  ) %>%
    plotly::layout(
      title = "Creencias del receptor por mensaje",
      barmode = "stack",
      xaxis = list(title = "Mensaje"),
      yaxis = list(title = "Probabilidad", range = c(0, 1))
    )
}

#' Graficar estrategia del emisor (qué mensaje envía cada tipo)
graficar_estrategia_emisor <- function(juego_senalizacion, pbe) {
  tipos <- juego_senalizacion$tipos
  mensajes <- juego_senalizacion$mensajes

  df <- data.frame(
    Tipo = tipos,
    Mensaje = vapply(tipos, function(t) pbe$estrategia_emisor[[t]], character(1)),
    stringsAsFactors = FALSE
  )

  # Crear matriz de frecuencias para heatmap
  matriz <- matrix(0, nrow = length(tipos), ncol = length(mensajes))
  rownames(matriz) <- tipos
  colnames(matriz) <- mensajes
  for (i in seq_along(tipos)) {
    m <- df$Mensaje[i]
    if (m %in% mensajes) {
      matriz[i, m] <- 1
    }
  }

  plotly::plot_ly(
    x = mensajes, y = tipos,
    z = matriz,
    type = "heatmap",
    colorscale = list(c(0, "#F5F5F5"), c(1, "#4A90E2")),
    showscale = FALSE,
    text = ifelse(matriz == 1, "✓", ""),
    texttemplate = "%{text}",
    textfont = list(size = 20)
  ) %>%
    plotly::layout(
      title = "Estrategia del emisor (tipo → mensaje)",
      xaxis = list(title = "Mensaje"),
      yaxis = list(title = "Tipo")
    )
}

#' Graficar estrategia del receptor (qué acción elige para cada mensaje)
graficar_estrategia_receptor <- function(juego_senalizacion, pbe) {
  mensajes <- juego_senalizacion$mensajes
  acciones <- juego_senalizacion$acciones_receptor

  df <- data.frame(
    Mensaje = mensajes,
    Accion = vapply(mensajes, function(m) pbe$estrategia_receptor[[m]], character(1)),
    stringsAsFactors = FALSE
  )

  plotly::plot_ly(
    data = df,
    x = ~Mensaje, y = ~Accion,
    type = "scatter", mode = "markers+text",
    text = ~Accion,
    textposition = "top center",
    marker = list(size = 15, color = "#D0021B")
  ) %>%
    plotly::layout(
      title = "Estrategia del receptor (mensaje → acción)",
      xaxis = list(title = "Mensaje"),
      yaxis = list(title = "Acción")
    )
}

#' Resumen visual de un PBE
resumen_visual_pbe <- function(juego_senalizacion, pbe) {
  tagList(
    h4("Resumen del PBE"),
    fluidRow(
      column(6, graficar_estrategia_emisor(juego_senalizacion, pbe)),
      column(6, graficar_estrategia_receptor(juego_senalizacion, pbe))
    ),
    graficar_creencias(juego_senalizacion, pbe)
  )
}