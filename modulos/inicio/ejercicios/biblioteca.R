# =============================================================================
# Ejercicios del módulo 'inicio'
# =============================================================================

ejercicios_inicio <- list(
  list(
    id = "inicio_01",
    tipo = "estatico",
    enunciado = "Dado el juego de suma cero con matriz de pagos $$A = \\begin{pmatrix} 3 & -1 \\\\ -2 & 4 \\end{pmatrix}$$, encuentra el valor del juego.",
    tipo_respuesta = "numerica",
    solucion = function() {
      # Valor minimax de la matriz A
      A <- matrix(c(3, -2, -1, 4), nrow = 2, byrow = TRUE)
      # Para 2x2, valor = (ad - bc) / (a + d - b - c)
      a <- A[1,1]; b <- A[1,2]; c <- A[2,1]; d <- A[2,2]
      (a*d - b*c) / (a + d - b - c)
    },
    comparador = function(respuesta, solucion) {
      iguales_numericos(as.numeric(respuesta), solucion, tol = 1e-4)
    },
    feedback = function(correcto, respuesta, solucion) {
      if (correcto) {
        "Correcto. El valor del juego es el punto de silla minimax."
      } else {
        sprintf("Incorrecto. Tu respuesta: %s. Pista: usa la fórmula para juegos 2x2 de suma cero.", respuesta)
      }
    },
    teoria_relacionada = c("minimax", "suma_cero")
  )
)