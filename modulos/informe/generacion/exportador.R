# =============================================================================
# exportador.R
# Generación y exportación de informes en HTML, PDF y LaTeX.
# =============================================================================

.estado_informe <- new.env(parent = emptyenv())
.estado_informe$secciones <- list()
.estado_informe$juego_actual <- NULL
.estado_informe$equilibrios <- list()
.estado_informe$ejercicios_resueltos <- list()
.estado_informe$teoria <- list()

#' Reiniciar el estado del informe
reiniciar_informe <- function() {
  .estado_informe$secciones <- list()
  .estado_informe$juego_actual <- NULL
  .estado_informe$equilibrios <- list()
  .estado_informe$ejercicios_resueltos <- list()
  .estado_informe$teoria <- list()
  invisible(TRUE)
}

#' Añadir juego actual al informe
agregar_juego_informe <- function(juego) {
  .estado_informe$juego_actual <- juego
  invisible(TRUE)
}

#' Añadir equilibrio al informe
agregar_equilibrio_informe <- function(eq) {
  .estado_informe$equilibrios[[length(.estado_informe$equilibrios) + 1]] <- eq
  invisible(TRUE)
}

#' Añadir ejercicio resuelto al informe
agregar_ejercicio_informe <- function(ej) {
  .estado_informe$ejercicios_resueltos[[length(.estado_informe$ejercicios_resueltos) + 1]] <- ej
  invisible(TRUE)
}

#' Añadir teoría al informe
agregar_teoria_informe <- function(seccion, latex) {
  .estado_informe$teoria[[seccion]] <- latex
  invisible(TRUE)
}

#' Obtener estado del informe
obtener_estado_informe <- function() {
  list(
    juego = .estado_informe$juego_actual,
    equilibrios = .estado_informe$equilibrios,
    ejercicios = .estado_informe$ejercicios_resueltos,
    teoria = .estado_informe$teoria
  )
}

#' Generar el contenido HTML del informe
#' @param secciones character vector con las secciones a incluir
#' @return character con HTML
generar_html_informe <- function(secciones = c("juego", "equilibrios", "teoria", "ejercicios")) {
  partes <- c()
  partes <- c(partes, "<div class='informe-contenido'>")
  partes <- c(partes, "<h1>Informe de Teoría de Juegos</h1>")
  partes <- c(partes, sprintf("<p>Generado: %s</p>", format(Sys.time(), "%Y-%m-%d %H:%M:%S")))

  # Juego
  if ("juego" %in% secciones && !is.null(.estado_informe$juego_actual)) {
    partes <- c(partes, "<h2>Juego analizado</h2>")
    j <- .estado_informe$juego_actual
    partes <- c(partes, sprintf("<p>Tipo: %s</p>", if (!is.null(j$tipo)) j$tipo else "?"))
    if (inherits(j, "JuegoEstatico")) {
      partes <- c(partes, "<h3>Matriz de pagos</h3>")
      A <- j$pagos[[1]]; B <- j$pagos[[2]]
      n <- nrow(A); m <- ncol(A)
      html_tabla <- "<table class='table table-bordered'><thead><tr><th></th>"
      for (jj in seq_len(m)) html_tabla <- paste0(html_tabla, "<th>", j$estrategias[[2]][jj], "</th>")
      html_tabla <- paste0(html_tabla, "</tr></thead><tbody>")
      for (ii in seq_len(n)) {
        html_tabla <- paste0(html_tabla, "<tr><th>", j$estrategias[[1]][ii], "</th>")
        for (jj in seq_len(m)) {
          html_tabla <- paste0(html_tabla, sprintf("<td>(%g, %g)</td>", A[ii, jj], B[ii, jj]))
        }
        html_tabla <- paste0(html_tabla, "</tr>")
      }
      html_tabla <- paste0(html_tabla, "</tbody></table>")
      partes <- c(partes, html_tabla)
    }
  }

  # Equilibrios
  if ("equilibrios" %in% secciones && length(.estado_informe$equilibrios) > 0) {
    partes <- c(partes, "<h2>Equilibrios calculados</h2>")
    for (eq in .estado_informe$equilibrios) {
      partes <- c(partes, sprintf("<p>Tipo: %s</p>", eq$tipo_equilibrio %||% "?"))
      if (!is.null(eq$equilibrio)) {
        partes <- c(partes, "<pre>")
        partes <- c(partes, paste(capture.output(str(eq$equilibrio)), collapse = "\n"))
        partes <- c(partes, "</pre>")
      }
    }
  }

  # Teoría
  if ("teoria" %in% secciones && length(.estado_informe$teoria) > 0) {
    partes <- c(partes, "<h2>Teoría</h2>")
    for (sec in names(.estado_informe$teoria)) {
      partes <- c(partes, sprintf("<h3>%s</h3>", sec))
      partes <- c(partes, paste0("<div class='latex-content'>",
                                  latex_a_html(.estado_informe$teoria[[sec]]),
                                  "</div>"))
    }
  }

  # Ejercicios
  if ("ejercicios" %in% secciones && length(.estado_informe$ejercicios_resueltos) > 0) {
    partes <- c(partes, "<h2>Ejercicios resueltos</h2>")
    for (ej in .estado_informe$ejercicios_resueltos) {
      partes <- c(partes, sprintf("<p><strong>%s</strong>: %s</p>",
                                   ej$ejercicio_id,
                                   if (isTRUE(ej$correcto)) "Correcto" else "Incorrecto"))
    }
  }

  partes <- c(partes, "</div>")
  paste(partes, collapse = "\n")
}

#' Generar LaTeX fuente del informe
generar_latex_informe <- function(secciones = c("juego", "equilibrios", "teoria", "ejercicios")) {
  partes <- c(
    "\\documentclass{article}",
    "\\usepackage[utf8]{inputenc}",
    "\\usepackage{amsmath, amssymb}",
    "\\begin{document}",
    "\\title{Informe de Teoría de Juegos}",
    "\\date{\\today}",
    "\\maketitle"
  )

  if ("teoria" %in% secciones && length(.estado_informe$teoria) > 0) {
    for (sec in names(.estado_informe$teoria)) {
      partes <- c(partes, sprintf("\\section{%s}", sec))
      partes <- c(partes, .estado_informe$teoria[[sec]])
    }
  }

  partes <- c(partes, "\\end{document}")
  paste(partes, collapse = "\n")
}

#' Exportar informe a HTML
exportar_html <- function(ruta, secciones = c("juego", "equilibrios", "teoria", "ejercicios")) {
  html <- generar_html_informe(secciones)
  plantilla <- paste0(
    "<!DOCTYPE html><html><head><meta charset='utf-8'>",
    "<title>Informe de Teoría de Juegos</title>",
    "<link rel='stylesheet' href='https://cdn.jsdelivr.net/npm/bootstrap@5.3.0/dist/css/bootstrap.min.css'>",
    "<script src='https://cdn.jsdelivr.net/npm/mathjax@3/es5/tex-mml-chtml.js'></script>",
    "</head><body class='container my-4'>",
    html,
    "</body></html>"
  )
  writeLines(plantilla, ruta, useBytes = TRUE)
  invisible(ruta)
}

#' Exportar informe a LaTeX
exportar_latex <- function(ruta, secciones = c("juego", "equilibrios", "teoria", "ejercicios")) {
  tex <- generar_latex_informe(secciones)
  writeLines(tex, ruta, useBytes = TRUE)
  invisible(ruta)
}

#' Exportar informe a PDF (requiere rmarkdown y LaTeX)
exportar_pdf <- function(ruta, secciones = c("juego", "equilibrios", "teoria", "ejercicios")) {
  if (!requireNamespace("rmarkdown", quietly = TRUE)) {
    stop("Paquete 'rmarkdown' requerido. Instala con install.packages('rmarkdown')")
  }
  html <- generar_html_informe(secciones)
  # Renderizar HTML a PDF con pagedown
  if (requireNamespace("pagedown", quietly = TRUE)) {
    tmp_html <- tempfile(fileext = ".html")
    exportar_html(tmp_html, secciones)
    pagedown::chrome_print(tmp_html, output = ruta)
    return(invisible(ruta))
  }
  # Fallback: usar rmarkdown con pandoc
  rmd_tmp <- tempfile(fileext = ".Rmd")
  writeLines(c(
    "---",
    "title: 'Informe de Teoría de Juegos'",
    "output: pdf_document",
    "---",
    "",
    html
  ), rmd_tmp)
  rmarkdown::render(rmd_tmp, output_file = ruta, quiet = TRUE)
  invisible(ruta)
}