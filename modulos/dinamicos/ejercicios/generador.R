# =============================================================================
# generador.R
# Generador paramétrico de ejercicios para 'dinamicos'.
# =============================================================================

#' Generar un ejercicio de backward induction aleatorio (árbol de 2 niveles)
generar_ejercicio_bi <- function(semilla = NULL) {
  if (!is.null(semilla)) set.seed(semilla)

  # Pagos aleatorios para los 3 terminales
  p1 <- sample(1:10, 2, replace = TRUE)  # terminal A
  p2 <- sample(1:10, 2, replace = TRUE)  # terminal C
  p3 <- sample(1:10, 2, replace = TRUE)  # terminal D

  nodos <- list(
    nuevo_nodo_decision("r", 1, c("A", "B"), list("t1", "n2")),
    nuevo_nodo_terminal("t1", p1),
    nuevo_nodo_decision("n2", 2, c("C", "D"), list("t2", "t3")),
    nuevo_nodo_terminal("t2", p2),
    nuevo_nodo_terminal("t3", p3)
  )
  juego <- nuevo_juego_dinamico_completo(nodos, raiz = "r")

  list(
    id = paste0("gen_bi_", paste(sample(letters, 6, replace = TRUE), collapse = "")),
    tipo = "dinamico",
    titulo = "Backward induction (generado)",
    enunciado = sprintf(
      paste0("J1 elige A (terminal: %g, %g) o B (J2 elige C: %g, %g o D: %g, %g). ",
             "¿Qué acción elige J1 en la raíz en el SPE? Responde A o B."),
      p1[1], p1[2], p2[1], p2[2], p3[1], p3[2]
    ),
    tipo_respuesta = "estructural",
    juego = juego,
    solucion = function(j) backward_induction(j)$spe,
    comparador = function(respuesta, solucion) {
      toupper(trimws(as.character(respuesta))) == toupper(solucion)
    },
    feedback = function(correcto, respuesta, solucion) {
      if (correcto) "Correcto."
      else sprintf("Incorrecto. Solución: %s. Pista: resuelve primero el nodo de J2.", solucion)
    },
    teoria_relacionada = c("spe")
  )
}

#' Generar un ejercicio de subasta de segundo precio con valores dados
generar_ejercicio_subasta <- function(semilla = NULL) {
  if (!is.null(semilla)) set.seed(semilla)

  v <- sort(sample(1:100, 3, replace = FALSE), decreasing = TRUE)

  list(
    id = paste0("gen_subasta_", paste(sample(letters, 6, replace = TRUE), collapse = "")),
    tipo = "dinamico",
    titulo = "Subasta de segundo precio (generado)",
    enunciado = sprintf(
      paste0("Tres postores tienen valores %g, %g y %g. En una subasta de segundo ",
             "precio, ¿cuánto paga el ganador? Responde con un número."),
      v[1], v[2], v[3]
    ),
    tipo_respuesta = "numerica",
    juego = NULL,
    solucion = function(j) v[2],
    comparador = function(respuesta, solucion) {
      iguales_numericos(as.numeric(respuesta), solucion, tol = 1e-3)
    },
    feedback = function(correcto, respuesta, solucion) {
      if (correcto) sprintf("Correcto. El ganador paga el segundo valor: %g.", solucion)
      else sprintf("Incorrecto. Tu respuesta: %s. Pista: paga la segunda oferta más alta.", respuesta)
    },
    teoria_relacionada = c("subastas")
  )
}