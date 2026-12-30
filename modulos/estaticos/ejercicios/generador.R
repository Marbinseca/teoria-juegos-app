# =============================================================================
# generador.R
# Generador paramétrico de ejercicios para 'estaticos'.
# Crea ejercicios nuevos con solución calculada dinámicamente.
# =============================================================================

#' Generar un ejercicio de Nash puro aleatorio
#' @param n_estrategias integer (2 o 3)
#' @param semilla integer opcional
#' @return list con el ejercicio generado
generar_ejercicio_nash_puro <- function(n_estrategias = 2, semilla = NULL) {
  if (!is.null(semilla)) set.seed(semilla)

  # Generar matriz de pagos aleatoria
  A <- matrix(sample(-5:10, n_estrategias^2, replace = TRUE), n_estrategias)
  B <- matrix(sample(-5:10, n_estrategias^2, replace = TRUE), n_estrategias)

  juego <- nuevo_juego_estatico(
    jugadores = c("J1", "J2"),
    estrategias = list(
      J1 = paste0("E", seq_len(n_estrategias)),
      J2 = paste0("E", seq_len(n_estrategias))
    ),
    pagos = list(A, B)
  )

  eqs <- nash_puro(juego)

  list(
    id = paste0("gen_nash_", paste(sample(letters, 6, replace = TRUE), collapse = "")),
    tipo = "estatico",
    titulo = "Nash puro (generado)",
    enunciado = paste0(
      "Dado el juego con matriz de pagos para J1: ",
      "$$A = ", matriz_a_latex(A), "$$ y para J2: ",
      "$$B = ", matriz_a_latex(B) + "$$ ",
      "encuentra todos los equilibrios de Nash puros."
    ),
    tipo_respuesta = "estructural",
    juego = juego,
    solucion = function(j) {
      eqs <- nash_puro(j)
      vapply(eqs, function(e) paste0("(", paste(e$etiquetas, collapse = ", "), ")"), character(1))
    },
    comparador = function(respuesta, solucion) {
      norm <- function(x) gsub("\\s+", "", toupper(as.character(x)))
      norm(respuesta) %in% norm(solucion)
    },
    feedback = function(correcto, respuesta, solucion) {
      if (correcto) "Correcto."
      else sprintf("Incorrecto. Solución: %s", paste(solucion, collapse = "; "))
    },
    teoria_relacionada = c("nash")
  )
}

#' Convertir una matriz a LaTeX pmatrix
matriz_a_latex <- function(M) {
  filas <- apply(M, 1, function(fila) paste(fila, collapse = " & "))
  paste0("\\begin{pmatrix} ", paste(filas, collapse = " \\\\ "), " \\end{pmatrix}")
}

#' Generar un ejercicio de valor minimax aleatorio (suma cero 2x2)
generar_ejercicio_minimax <- function(semilla = NULL) {
  if (!is.null(semilla)) set.seed(semilla)

  A <- matrix(sample(-10:10, 4, replace = TRUE), 2, byrow = TRUE)
  # Asegurar que no es degenerado
  denom <- A[1,1] + A[2,2] - A[1,2] - A[2,1]
  if (abs(denom) < 1e-6) {
    A[1,1] <- A[1,1] + 1
  }

  juego <- nuevo_juego_estatico(
    jugadores = c("J1", "J2"),
    estrategias = list(J1 = c("a1", "a2"), J2 = c("b1", "b2")),
    pagos = list(A, -A)
  )

  list(
    id = paste0("gen_minimax_", paste(sample(letters, 6, replace = TRUE), collapse = "")),
    tipo = "estatico",
    titulo = "Valor minimax (generado)",
    enunciado = paste0(
      "Dado el juego de suma cero con matriz de pagos ",
      "$$A = ", matriz_a_latex(A), "$$ ",
      "encuentra el valor minimax."
    ),
    tipo_respuesta = "numerica",
    juego = juego,
    solucion = function(j) minimax(j)$valor,
    comparador = function(respuesta, solucion) {
      iguales_numericos(as.numeric(respuesta), solucion, tol = 1e-3)
    },
    feedback = function(correcto, respuesta, solucion) {
      if (correcto) sprintf("Correcto. Valor minimax: %.3f", solucion)
      else sprintf("Incorrecto. Tu respuesta: %s. Pista: usa la fórmula 2x2.", respuesta)
    },
    teoria_relacionada = c("minimax")
  )
}