# =============================================================================
# camino_equilibrio.R
# Visualización del camino de equilibrio en un árbol de juego.
# Muestra el árbol con el camino SPE resaltado y los pagos resultantes.
# =============================================================================

#' Graficar camino de equilibrio
#' @param juego JuegoDinamico
#' @param resultado list con spe, camino, pagos (de backward_induction o spe)
#' @return objeto visNetwork
graficar_camino_equilibrio <- function(juego, resultado) {
  if (!requireNamespace("visNetwork", quietly = TRUE)) {
    stop("Paquete 'visNetwork' requerido")
  }

  # Reutilizar graficar_arbol con resaltar_camino
  graficar_arbol(juego, resaltar_camino = resultado$camino)
}

#' Graficar tabla de estrategias SPE
tabla_estrategias_spe <- function(resultado) {
  if (is.null(resultado$estrategias) || length(resultado$estrategias) == 0) {
    return(div(class = "alert alert-info", "No hay estrategias SPE disponibles."))
  }

  filas <- lapply(names(resultado$estrategias), function(nodo_id) {
    tags$tr(
      tags$td(nodo_id),
      tags$td(as.character(resultado$estrategias[[nodo_id]]))
    )
  })

  tags$table(
    class = "table table-striped",
    tags$thead(tags$tr(tags$th("Nodo"), tags$th("Acción SPE"))),
    tags$tbody(filas)
  )
}

#' Graficar pagos del equilibrio
graficar_pagos_equilibrio <- function(resultado) {
  if (is.null(resultado$pagos)) return(NULL)

  df <- data.frame(
    Jugador = paste0("J", seq_along(resultado$pagos)),
    Pago = resultado$pagos
  )

  plotly::plot_ly(
    data = df,
    x = ~Jugador, y = ~Pago,
    type = "bar",
    text = ~sprintf("%g", Pago),
    textposition = "outside",
    marker = list(color = "#4A90E2")
  ) %>%
    plotly::layout(
      title = "Pagos en el equilibrio",
      xaxis = list(title = ""),
      yaxis = list(title = "Pago")
    )
}

#' Comparar equilibrio vs. óptimo social
comparar_equilibrio_optimo <- function(juego, resultado) {
  # Calcular pagos de todos los perfiles terminales
  terminales <- Filter(function(n) n$tipo == "terminal", juego$nodos)
  pagos_terminales <- lapply(terminales, function(n) n$pagos)

  # Suma de pagos (bienestar social)
  bienestar <- vapply(pagos_terminales, sum, numeric(1))
  max_bienestar <- max(bienestar)
  idx_optimo <- which.max(bienestar)

  bienestar_eq <- sum(resultado$pagos)

  list(
    bienestar_equilibrio = bienestar_eq,
    bienestar_optimo = max_bienestar,
    perdida_social = max_bienestar - bienestar_eq,
    es_optimo = abs(bienestar_eq - max_bienestar) < 1e-6,
    pagos_optimo = pagos_terminales[[idx_optimo]]
  )
}