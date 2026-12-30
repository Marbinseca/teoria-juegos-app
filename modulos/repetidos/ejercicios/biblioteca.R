# =============================================================================
# biblioteca.R
# Ejercicios curados del módulo 'repetidos' con verificación automática.
# =============================================================================

ejercicios_repetidos <- list(

  list(
    id = "rep_01_delta_dp",
    tipo = "repetido",
    titulo = "δ crítico en el Dilema del Prisionero",
    enunciado = paste0(
      "En el Dilema del Prisionero con $T=5, R=3, P=1, S=0$, ",
      "¿cuál es el δ crítico para sostener la cooperación con grim trigger? ",
      "Responde con un número entre 0 y 1."
    ),
    tipo_respuesta = "numerica",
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
      delta_critico_grim(juego, c(1, 1), c(2, 2))$delta_critico
    },
    comparador = function(respuesta, solucion) {
      iguales_numericos(as.numeric(respuesta), solucion, tol = 1e-3)
    },
    feedback = function(correcto, respuesta, solucion) {
      if (correcto) sprintf("Correcto. δ crítico = %.3f.", solucion)
      else sprintf("Incorrecto. Tu respuesta: %s. Pista: (T-R)/(T-P) = (5-3)/(5-1).", respuesta)
    },
    teoria_relacionada = c("folk_theorem")
  ),

  list(
    id = "rep_02_cooperacion_sostenible",
    tipo = "repetido",
    titulo = "¿Es sostenible la cooperación?",
    enunciado = paste0(
      "Con δ = 0.6 en el Dilema del Prisionero (T=5, R=3, P=1, S=0), ",
      "¿es sostenible la cooperación con grim trigger? Responde sí o no."
    ),
    tipo_respuesta = "booleana",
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
      res <- delta_critico_grim(juego, c(1, 1), c(2, 2))
      res$delta_critico <= 0.6
    },
    comparador = function(respuesta, solucion) {
      as.logical(tolower(trimws(respuesta))) == solucion
    },
    feedback = function(correcto, respuesta, solucion) {
      if (correcto) "Correcto. δ = 0.6 >= 0.5, la cooperación es sostenible."
      else sprintf("Incorrecto. Tu respuesta: %s. Pista: compara δ con el δ crítico (0.5).", respuesta)
    },
    teoria_relacionada = c("folk_theorem")
  ),

  list(
    id = "rep_03_horizonte_finito",
    tipo = "repetido",
    titulo = "Paradoja de la cadena",
    enunciado = paste0(
      "En un juego repetido finito con horizonte conocido, ¿cuál es el único ",
      "equilibrio por inducción hacia atrás? Responde: cooperar o desertar."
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
    solucion = function(juego) "desertar",
    comparador = function(respuesta, solucion) {
      tolower(trimws(respuesta)) == solucion
    },
    feedback = function(correcto, respuesta, solucion) {
      if (correcto) "Correcto. En el último período se deserta, y por inducción hacia atrás en todos."
      else sprintf("Incorrecto. Tu respuesta: %s. Pista: ¿qué pasa en el último período?", respuesta)
    },
    teoria_relacionada = c("folk_theorem")
  )
)

obtener_ejercicio_repetido <- function(id) {
  for (ej in ejercicios_repetidos) {
    if (ej$id == id) return(ej)
  }
  NULL
}

listar_ejercicios_repetidos <- function() {
  vapply(ejercicios_repetidos, function(ej) ej$id, character(1))
}