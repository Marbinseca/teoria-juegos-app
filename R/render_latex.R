# =============================================================================
# render_latex.R
# Motor de renderizado LaTeX para Shiny con MathJax.
# Convierte estructura LaTeX (secciones, listas, énfasis, teoremas) a HTML,
# y deja las fórmulas matemáticas intactas para que MathJax las procese.
# Funciona aunque el archivo .tex esté en una sola línea.
# =============================================================================

#' Leer archivo .tex y devolver su contenido
leer_tex <- function(ruta) {
  if (!file.exists(ruta)) {
    log_warn(sprintf("Archivo LaTeX no existe: %s", ruta))
    return("")
  }
  paste(readLines(ruta, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
}

#' Convertir estructura LaTeX a HTML (sin tocar fórmulas)
#' @param latex character con el contenido LaTeX
#' @return character con HTML
latex_a_html <- function(latex) {
  x <- latex

  # Normalizar: asegurar que los comandos tengan espacio o salto antes
  # (evita que \section se pegue a texto anterior)

  # --- Encabezados ---
  x <- gsub("\\\\section\\*?\\{([^}]*)\\}", "\n<h2>\\1</h2>\n", x, perl = TRUE)
  x <- gsub("\\\\subsection\\*?\\{([^}]*)\\}", "\n<h3>\\1</h3>\n", x, perl = TRUE)
  x <- gsub("\\\\subsubsection\\*?\\{([^}]*)\\}", "\n<h4>\\1</h4>\n", x, perl = TRUE)

  # --- Énfasis ---
  x <- gsub("\\\\textbf\\{([^}]*)\\}", "<strong>\\1</strong>", x, perl = TRUE)
  x <- gsub("\\\\textit\\{([^}]*)\\}", "<em>\\1</em>", x, perl = TRUE)
  x <- gsub("\\\\emph\\{([^}]*)\\}", "<em>\\1</em>", x, perl = TRUE)

  # --- Listas itemize ---
  x <- gsub("\\\\begin\\{itemize\\}", "\n<ul>\n", x, perl = TRUE)
  x <- gsub("\\\\end\\{itemize\\}", "\n</ul>\n", x, perl = TRUE)
  x <- gsub("\\\\item\\s*", "\n<li>", x, perl = TRUE)

  # --- Listas enumerate ---
  x <- gsub("\\\\begin\\{enumerate\\}", "\n<ol>\n", x, perl = TRUE)
  x <- gsub("\\\\end\\{enumerate\\}", "\n</ol>\n", x, perl = TRUE)

  # --- Teoremas ---
  x <- gsub("\\\\begin\\{theorem\\}\\[([^]]*)\\]",
            "\n<div class='teorema'><strong>Teorema (\\1).</strong> ", x, perl = TRUE)
  x <- gsub("\\\\begin\\{theorem\\}",
            "\n<div class='teorema'><strong>Teorema.</strong> ", x, perl = TRUE)
  x <- gsub("\\\\end\\{theorem\\}", "</div>\n", x, perl = TRUE)

  # --- Definiciones ---
  x <- gsub("\\\\begin\\{definition\\}\\[([^]]*)\\]",
            "\n<div class='definicion'><strong>Definición (\\1).</strong> ", x, perl = TRUE)
  x <- gsub("\\\\begin\\{definition\\}",
            "\n<div class='definicion'><strong>Definición.</strong> ", x, perl = TRUE)
  x <- gsub("\\\\end\\{definition\\}", "</div>\n", x, perl = TRUE)

  # --- Cerrar <li> automáticamente ---
  # Reemplazar </ul> y </ol> por </li></ul> y </li></ol> si el último li no está cerrado
  # (aproximación: cerrar cada <li> antes de </ul> o </ol>)
  x <- gsub("<li>([^<]*)</ul>", "<li>\\1</li></ul>", x, perl = TRUE)
  x <- gsub("<li>([^<]*)</ol>", "<li>\\1</li></ol>", x, perl = TRUE)
  # Más general: cerrar <li> antes de siguiente <li>
  x <- gsub("<li>([^<]*)<li>", "<li>\\1</li><li>", x, perl = TRUE)

  # Mantener cada ecuación display completa dentro de un único bloque HTML.
  lineas <- strsplit(x, "\n", fixed = TRUE)[[1]]
  bloques <- character()
  bloque_matematico <- character()
  dentro_de_matematicas <- FALSE
  for (linea in lineas) {
    if (dentro_de_matematicas) {
      bloque_matematico <- c(bloque_matematico, linea)
      if (grepl("\\]", linea, fixed = TRUE) ||
          grepl("$$", linea, fixed = TRUE)) {
        bloques <- c(bloques, paste(bloque_matematico, collapse = " "))
        bloque_matematico <- character()
        dentro_de_matematicas <- FALSE
      }
    } else {
      abre_matematicas <- grepl("\\[", linea, fixed = TRUE) ||
        grepl("$$", linea, fixed = TRUE)
      cierra_matematicas <- grepl("\\]", linea, fixed = TRUE) ||
        grepl("$$", linea, fixed = TRUE)
      if (abre_matematicas && !cierra_matematicas) {
        bloque_matematico <- linea
        dentro_de_matematicas <- TRUE
      } else {
        bloques <- c(bloques, linea)
      }
    }
  }
  if (dentro_de_matematicas) {
    bloques <- c(bloques, paste(bloque_matematico, collapse = " "))
  }

  # --- Párrafos ---
  bloques <- vapply(bloques, function(b) {
    b_trim <- trimws(b)
    if (b_trim == "") return("")
    if (grepl("^<(h[1-6]|ul|ol|div|p|table|/ul|/ol)", b_trim)) return(b_trim)
    # Si es un <li> que no cerró, cerrarlo
    if (grepl("^<li>", b_trim) && !grepl("</li>$", b_trim)) {
      return(paste0(b_trim, "</li>"))
    }
    paste0("<p>", b_trim, "</p>")
  }, character(1))
  x <- paste(bloques, collapse = "\n")

  x
}

#' Renderizar LaTeX en UI (con MathJax)
#' @param contenido character con LaTeX
#' @return shiny tag con HTML y script para re-renderizar MathJax
renderizar_latex <- function(contenido) {
  html <- latex_a_html(contenido)
  tagList(
    tags$div(class = "latex-content tex2jax_process", HTML(html)),
    tags$script(HTML("
      (function() {
        var run = function() {
          if (window.MathJax && MathJax.typesetPromise) {
            MathJax.typesetPromise();
          } else if (window.MathJax && MathJax.Hub) {
            MathJax.Hub.Queue(['Typeset', MathJax.Hub]);
          }
        };
        if (document.readyState === 'complete') {
          setTimeout(run, 100);
        } else {
          window.addEventListener('load', function() { setTimeout(run, 100); });
        }
      })();
    "))
  )
}

#' Renderizar LaTeX dinámico (para usar en renderUI)
renderizar_latex_dinamico <- function(contenido) {
  html <- latex_a_html(contenido)
  tags$div(
    class = "latex-content tex2jax_process",
    HTML(html),
    tags$script(HTML("
      setTimeout(function() {
        if (window.MathJax && MathJax.typesetPromise) {
          MathJax.typesetPromise();
        } else if (window.MathJax && MathJax.Hub) {
          MathJax.Hub.Queue(['Typeset', MathJax.Hub]);
        }
      }, 150);
    "))
  )
}

#' Cargar archivos .tex de un módulo
cargar_teoria_modulo <- function(manifiesto) {
  archivos <- manifiesto$teoria
  if (length(archivos) == 0) return(list())
  resultado <- list()
  for (archivo in archivos) {
    ruta <- file.path(manifiesto$.ruta, archivo)
    nombre <- tools::file_path_sans_ext(basename(archivo))
    resultado[[nombre]] <- leer_tex(ruta)
  }
  resultado
}