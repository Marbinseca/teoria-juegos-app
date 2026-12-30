# =============================================================================
# arbol_interactivo.R
# Visualización de árboles de juego con visNetwork.
# Muestra nodos de decisión, nodos terminales, aristas (acciones) y
# conjuntos de información (agrupados visualmente).
# =============================================================================

#' Graficar árbol de juego interactivo con visNetwork
#' @param juego JuegoDinamico
#' @param resaltar_camino character vector de acciones del camino de equilibrio (opcional)
#' @return objeto visNetwork
graficar_arbol <- function(juego, resaltar_camino = NULL) {
  if (!requireNamespace("visNetwork", quietly = TRUE)) {
    stop("Paquete 'visNetwork' requerido. Instala con install.packages('visNetwork')")
  }

  # --- Construir nodos -----------------------------------------------------
  nodos_df <- data.frame(
    id = character(),
    label = character(),
    group = character(),
    shape = character(),
    color = character(),
    stringsAsFactors = FALSE
  )

  for (n in juego$nodos) {
    if (n$tipo == "decision") {
      nodos_df <- rbind(nodos_df, data.frame(
        id = n$id,
        label = paste0("J", n$jugador),
        group = paste0("J", n$jugador),
        shape = "box",
        color = "#4A90E2",
        stringsAsFactors = FALSE
      ))
    } else {
      # Terminal: mostrar pagos
      pagos_str <- paste(sprintf("%g", n$pagos), collapse = ", ")
      nodos_df <- rbind(nodos_df, data.frame(
        id = n$id,
        label = paste0("(", pagos_str, ")"),
        group = "terminal",
        shape = "ellipse",
        color = "#7ED321",
        stringsAsFactors = FALSE
      ))
    }
  }

  # --- Construir aristas ---------------------------------------------------
  aristas_df <- data.frame(
    from = character(),
    to = character(),
    label = character(),
    stringsAsFactors = FALSE
  )

  for (n in juego$nodos) {
    if (n$tipo == "decision") {
      for (k in seq_along(n$acciones)) {
        aristas_df <- rbind(aristas_df, data.frame(
          from = n$id,
          to = n$hijos[[k]],
          label = n$acciones[k],
          stringsAsFactors = FALSE
        ))
      }
    }
  }

  # --- Resaltar camino de equilibrio --------------------------------------
  if (!is.null(resaltar_camino) && length(resaltar_camino) > 0) {
    # Marcar aristas del camino
    aristas_df$color <- "#CCCCCC"
    aristas_df$width <- 1
    for (k in seq_along(resaltar_camino)) {
      idx <- which(aristas_df$label == resaltar_camino[k])
      if (length(idx) > 0) {
        aristas_df$color[idx[1]] <- "#D0021B"
        aristas_df$width[idx[1]] <- 4
      }
    }
  } else {
    aristas_df$color <- "#888888"
    aristas_df$width <- 2
  }

  # --- Grafo visNetwork ----------------------------------------------------
  visNetwork::visNetwork(nodos_df, aristas_df, width = "100%", height = "500px") %>%
    visNetwork::visOptions(highlightNearest = TRUE, nodesIdSelection = TRUE) %>%
    visNetwork::visPhysics(stabilization = TRUE) %>%
    visNetwork::visEdges(arrows = "to", smooth = FALSE, font = list(align = "middle")) %>%
    visNetwork::visInteraction(navigationButtons = TRUE, dragNodes = TRUE)
}

#' Graficar árbol con layout jerárquico (alternativa)
graficar_arbol_jerarquico <- function(juego, resaltar_camino = NULL) {
  if (!requireNamespace("visNetwork", quietly = TRUE)) {
    stop("Paquete 'visNetwork' requerido")
  }

  # Igual que graficar_arbol pero con layout jerárquico
  nodos_df <- data.frame(
    id = vapply(juego$nodos, function(n) n$id, character(1)),
    label = vapply(juego$nodos, function(n) {
      if (n$tipo == "decision") paste0("J", n$jugador)
      else paste0("(", paste(sprintf("%g", n$pagos), collapse = ", "), ")")
    }, character(1)),
    group = vapply(juego$nodos, function(n) {
      if (n$tipo == "decision") paste0("J", n$jugador) else "terminal"
    }, character(1)),
    shape = vapply(juego$nodos, function(n) {
      if (n$tipo == "decision") "box" else "ellipse"
    }, character(1)),
    stringsAsFactors = FALSE
  )

  aristas_df <- data.frame(
    from = character(), to = character(), label = character(),
    stringsAsFactors = FALSE
  )

  for (n in juego$nodos) {
    if (n$tipo == "decision") {
      for (k in seq_along(n$acciones)) {
        aristas_df <- rbind(aristas_df, data.frame(
          from = n$id, to = n$hijos[[k]], label = n$acciones[k],
          stringsAsFactors = FALSE
        ))
      }
    }
  }

  visNetwork::visNetwork(nodos_df, aristas_df, width = "100%", height = "500px") %>%
    visNetwork::visHierarchicalLayout(direction = "LR", levelSeparation = 150) %>%
    visNetwork::visEdges(arrows = "to") %>%
    visNetwork::visInteraction(navigationButtons = TRUE)
}

#' Convertir árbol a formato DOT (para exportación)
arbol_a_dot <- function(juego) {
  lineas <- c("digraph G {", "  rankdir=LR;")

  for (n in juego$nodos) {
    if (n$tipo == "decision") {
      lineas <- c(lineas, sprintf('  "%s" [label="J%d", shape=box, style=filled, fillcolor=lightblue];',
                                   n$id, n$jugador))
    } else {
      pagos_str <- paste(sprintf("%g", n$pagos), collapse = ", ")
      lineas <- c(lineas, sprintf('  "%s" [label="(%s)", shape=ellipse, style=filled, fillcolor=lightgreen];',
                                   n$id, pagos_str))
    }
  }

  for (n in juego$nodos) {
    if (n$tipo == "decision") {
      for (k in seq_along(n$acciones)) {
        lineas <- c(lineas, sprintf('  "%s" -> "%s" [label="%s"];',
                                     n$id, n$hijos[[k]], n$acciones[k]))
      }
    }
  }

  lineas <- c(lineas, "}")
  paste(lineas, collapse = "\n")
}