# =============================================================================
# generador.R
# Generador paramétrico de ejercicios para 'evolutivos'.
# =============================================================================

generar_ejercicio_ess <- function(semilla = NULL) {
  if (!is.null(semilla)) set.seed(semilla)

  # Juego de coordinación aleatorio
  a <- sample(1:5, 1)
  d <- sample(1:5, 1)
  A <- matrix(c(a, 0, 0, d), 2, byrow = TRUE)

  juego <- nuevo_juego_estatico(
    jugadores = c("J1", "J2"),
    estrategias = list(J1 = c("A", "B"), J2 = c("A", "B")),
    pagos = list(A, A)
  )

  list(
    id = paste0("gen_ess_", paste(sample(letters, 6, replace = TRUE), collapse = "")),
    tipo = "evolutivo",
    titulo = "ESS (generado)",
    enunciado = sprintf(
      paste0("Dado el juego con $A = \\begin{pmatrix} %g & 0 \\\\ 0 & %g \\end{pmatrix}$, ",
             "¿cuántas ESS puras hay? Responde con un número entero."),
      a, d
    ),
    tipo_respuesta = "numerica",
    juego = juego,
    solucion = function(j) {
      A <- matriz_pagos_evolutiva(j)
      length(encontrar_ess(A)$ess_puras)
    },
    comparador = function(respuesta, solucion) {
      iguales_numericos(as.numeric(respuesta), solucion, tol = 1e-6)
    },
    feedback = function(correcto, respuesta, solucion) {
      if (correcto) sprintf("Correcto. Hay %d ESS puras.", solucion)
      else sprintf("Incorrecto. Tu respuesta: %s. Pista: verifica cada estrategia pura.", respuesta)
    },
    teoria_relacionada = c("ess")
  )
}