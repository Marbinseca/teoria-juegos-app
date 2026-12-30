# =============================================================================
# biblioteca.R
# Ejercicios curados del módulo 'estaticos' con verificación automática.
# Cada ejercicio declara:
#   - id, tipo, enunciado (LaTeX)
#   - juego (o parámetros para construirlo)
#   - tipo_respuesta: "numerica" | "simbolica" | "estructural" | "conjunto" | "booleana"
#   - solucion: función que calcula la solución dinámicamente
#   - comparador: función(respuesta, solucion) -> logical
#   - feedback: función(correcto, respuesta, solucion) -> character
#   - teoria_relacionada: character vector
# =============================================================================

ejercicios_estaticos <- list(

  # ---------------------------------------------------------------------------
  # Ejercicio 1: Nash puro en Dilema del Prisionero
  # ---------------------------------------------------------------------------
  list(
    id = "est_01_nash_puro_dp",
    tipo = "estatico",
    titulo = "Nash puro en el Dilema del Prisionero",
    enunciado = paste0(
      "Considera el Dilema del Prisionero con matriz de pagos ",
      "$$A = \\begin{pmatrix} 3 & 0 \\\\ 5 & 1 \\end{pmatrix}, \\quad ",
      "B = \\begin{pmatrix} 3 & 5 \\\\ 0 & 1 \\end{pmatrix}.$$ ",
      "¿Cuál es el único equilibrio de Nash en estrategias puras? ",
      "Responde con el perfil de estrategias, por ejemplo: (C, C) o (D, D)."
    ),
    tipo_respuesta = "estructural",
    construir_juego = function() {
      nuevo_juego_estatico(
        jugadores = c("J1", "J2"),
        estrategias = list(J1 = c("C", "D"), J2 = c("C", "D")),
        pagos = list(
          matrix(c(3, 0, 5, 1), 2, byrow = TRUE),
          matrix(c(3, 5, 0, 1), 2, byrow = TRUE)
        )
      )
    },
    solucion = function(juego) {
      eqs <- nash_puro(juego)
      if (length(eqs) == 0) return(character())
      vapply(eqs, function(e) paste0("(", paste(e$etiquetas, collapse = ", "), ")"), character(1))
    },
    comparador = function(respuesta, solucion) {
      norm <- function(x) gsub("\\s+", "", toupper(as.character(x)))
      norm(respuesta) %in% norm(solucion)
    },
    feedback = function(correcto, respuesta, solucion) {
      if (correcto) {
        "Correcto. En (D, D), ningún jugador puede mejorar desviándose unilateralmente: D domina estrictamente a C."
      } else {
        sprintf("Incorrecto. Tu respuesta: %s. Pista: compara los pagos de desviarse de (C, C) y de (D, D).", respuesta)
      }
    },
    teoria_relacionada = c("nash", "dominancia")
  ),

  # ---------------------------------------------------------------------------
  # Ejercicio 2: Nash mixto en Matching Pennies
  # ---------------------------------------------------------------------------
  list(
    id = "est_02_nash_mixto_mp",
    tipo = "estatico",
    titulo = "Nash mixto en Matching Pennies",
    enunciado = paste0(
      "En Matching Pennies, $$A = \\begin{pmatrix} 1 & -1 \\\\ -1 & 1 \\end{pmatrix}, \\quad ",
      "B = -A.$$ ",
      "¿Cuál es la probabilidad $p$ con la que el jugador 1 juega H en el equilibrio mixto? ",
      "Responde con un número entre 0 y 1 (por ejemplo, 0.5)."
    ),
    tipo_respuesta = "numerica",
    construir_juego = function() {
      A <- matrix(c(1, -1, -1, 1), 2, byrow = TRUE)
      nuevo_juego_estatico(
        jugadores = c("J1", "J2"),
        estrategias = list(J1 = c("H", "T"), J2 = c("H", "T")),
        pagos = list(A, -A)
      )
    },
    solucion = function(juego) {
      eq <- nash_mixto_2x2(juego)
      if (!eq$existe) return(NA_real_)
      eq$p
    },
    comparador = function(respuesta, solucion) {
      iguales_numericos(as.numeric(respuesta), solucion, tol = 1e-3)
    },
    feedback = function(correcto, respuesta, solucion) {
      if (correcto) {
        sprintf("Correcto. p = %.3f. El equilibrio mixto es (0.5, 0.5) para ambos jugadores.", solucion)
      } else {
        sprintf("Incorrecto. Tu respuesta: %s. Pista: iguala los pagos esperados de H y T para J1.", respuesta)
      }
    },
    teoria_relacionada = c("nash")
  ),

  # ---------------------------------------------------------------------------
  # Ejercicio 3: Dominancia estricta
  # ---------------------------------------------------------------------------
  list(
    id = "est_03_dominancia",
    tipo = "estatico",
    titulo = "Estrategia estrictamente dominada",
    enunciado = paste0(
      "En el Dilema del Prisionero con $A = \\begin{pmatrix} 3 & 0 \\\\ 5 & 1 \\end{pmatrix}$, ",
      "¿qué estrategia del jugador 1 está estrictamente dominada? ",
      "Responde con el nombre de la estrategia (C o D)."
    ),
    tipo_respuesta = "estructural",
    construir_juego = function() {
      nuevo_juego_estatico(
        jugadores = c("J1", "J2"),
        estrategias = list(J1 = c("C", "D"), J2 = c("C", "D")),
        pagos = list(
          matrix(c(3, 0, 5, 1), 2, byrow = TRUE),
          matrix(c(3, 5, 0, 1), 2, byrow = TRUE)
        )
      )
    },
    solucion = function(juego) {
      dom <- estrategias_dominadas(juego, 1, "estricta")
      juego$estrategias$J1[dom]
    },
    comparador = function(respuesta, solucion) {
      toupper(trimws(as.character(respuesta))) %in% toupper(solucion)
    },
    feedback = function(correcto, respuesta, solucion) {
      if (correcto) "Correcto. C está estrictamente dominada por D para J1."
      else sprintf("Incorrecto. Tu respuesta: %s. Pista: compara los pagos de C y D para cada acción de J2.", respuesta)
    },
    teoria_relacionada = c("dominancia")
  ),

  # ---------------------------------------------------------------------------
  # Ejercicio 4: Valor minimax
  # ---------------------------------------------------------------------------
  list(
    id = "est_04_minimax",
    tipo = "estatico",
    titulo = "Valor minimax de un juego de suma cero",
    enunciado = paste0(
      "Considera el juego de suma cero con matriz de pagos para J1 ",
      "$$A = \\begin{pmatrix} 3 & -1 \\\\ -2 & 4 \\end{pmatrix}.$$ ",
      "¿Cuál es el valor minimax del juego? Responde con un número."
    ),
    tipo_respuesta = "numerica",
    construir_juego = function() {
      A <- matrix(c(3, -1, -2, 4), 2, byrow = TRUE)
      nuevo_juego_estatico(
        jugadores = c("J1", "J2"),
        estrategias = list(J1 = c("a1", "a2"), J2 = c("b1", "b2")),
        pagos = list(A, -A)
      )
    },
    solucion = function(juego) {
      minimax(juego)$valor
    },
    comparador = function(respuesta, solucion) {
      iguales_numericos(as.numeric(respuesta), solucion, tol = 1e-3)
    },
    feedback = function(correcto, respuesta, solucion) {
      if (correcto) {
        sprintf("Correcto. El valor minimax es %.3f.", solucion)
      } else {
        sprintf("Incorrecto. Tu respuesta: %s. Pista: usa la fórmula para 2x2 de suma cero.", respuesta)
      }
    },
    teoria_relacionada = c("minimax")
  ),

  # ---------------------------------------------------------------------------
  # Ejercicio 5: Eliminación iterativa
  # ---------------------------------------------------------------------------
  list(
    id = "est_05_eliminacion_iterativa",
    tipo = "estatico",
    titulo = "Resultado de la eliminación iterativa",
    enunciado = paste0(
      "En el juego con $A = \\begin{pmatrix} 2 & 0 \\\\ 0 & 1 \\end{pmatrix}, ",
      "B = \\begin{pmatrix} 1 & 0 \\\\ 0 & 2 \\end{pmatrix}$ (Batalla de Sexos), ",
      "¿cuántos equilibrios de Nash puros hay? Responde con un número entero."
    ),
    tipo_respuesta = "numerica",
    construir_juego = function() {
      nuevo_juego_estatico(
        jugadores = c("J1", "J2"),
        estrategias = list(J1 = c("O", "B"), J2 = c("O", "B")),
        pagos = list(
          matrix(c(2, 0, 0, 1), 2, byrow = TRUE),
          matrix(c(1, 0, 0, 2), 2, byrow = TRUE)
        )
      )
    },
    solucion = function(juego) {
      length(nash_puro(juego))
    },
    comparador = function(respuesta, solucion) {
      iguales_numericos(as.numeric(respuesta), solucion, tol = 1e-6)
    },
    feedback = function(correcto, respuesta, solucion) {
      if (correcto) sprintf("Correcto. Hay %d equilibrios puros: (O, O) y (B, B).", solucion)
      else sprintf("Incorrecto. Tu respuesta: %s. Pista: verifica ambos perfiles de coordinación.", respuesta)
    },
    teoria_relacionada = c("nash")
  ),

  # ---------------------------------------------------------------------------
  # Ejercicio 6: Trembling hand
  # ---------------------------------------------------------------------------
  list(
    id = "est_06_thpe",
    tipo = "estatico",
    titulo = "Trembling hand perfect equilibrium",
    enunciado = paste0(
      "En un juego de coordinación con dos equilibrios puros (A, A) y (B, B) ",
      "donde (A, A) da pagos (2, 2) y (B, B) da pagos (1, 1), ",
      "¿cuál es el equilibrio trembling hand perfect? ",
      "Responde con el perfil: (A, A) o (B, B)."
    ),
    tipo_respuesta = "estructural",
    construir_juego = function() {
      nuevo_juego_estatico(
        jugadores = c("J1", "J2"),
        estrategias = list(J1 = c("A", "B"), J2 = c("A", "B")),
        pagos = list(
          matrix(c(2, 0, 0, 1), 2, byrow = TRUE),
          matrix(c(2, 0, 0, 1), 2, byrow = TRUE)
        )
      )
    },
    solucion = function(juego) {
      th <- trembling_hand(juego)
      if (th$n_thpe == 0) return(character())
      vapply(th$thpe, function(e) paste0("(", paste(e$etiquetas, collapse = ", "), ")"), character(1))
    },
    comparador = function(respuesta, solucion) {
      norm <- function(x) gsub("\\s+", "", toupper(as.character(x)))
      norm(respuesta) %in% norm(solucion)
    },
    feedback = function(correcto, respuesta, solucion) {
      if (correcto) "Correcto. (A, A) es robusto a perturbaciones pequeñas."
      else sprintf("Incorrecto. Tu respuesta: %s. Pista: el equilibrio con pagos más altos suele ser THPE.", respuesta)
    },
    teoria_relacionada = c("nash")
  )
)

#' Obtener un ejercicio por id
obtener_ejercicio_estatico <- function(id) {
  for (ej in ejercicios_estaticos) {
    if (ej$id == id) return(ej)
  }
  NULL
}

#' Listar ids de ejercicios disponibles
listar_ejercicios_estaticos <- function() {
  vapply(ejercicios_estaticos, function(ej) ej$id, character(1))
}