# =============================================================================
# Ejercicios del módulo 'laboratorio'
# =============================================================================

ejercicios_laboratorio <- list(
  list(
    id = "lab_01_sensibilidad_delta",
    tipo = "laboratorio",
    titulo = "Sensibilidad de δ crítico",
    enunciado = paste0(
      "En el Dilema del Prisionero con $T=5, R=3, P=1, S=0$, ",
      "¿cuál es el δ crítico para sostener la cooperación con grim trigger? ",
      "Responde con un número."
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
      else sprintf("Incorrecto. Tu respuesta: %s. Pista: (T-R)/(T-P).", respuesta)
    },
    teoria_relacionada = c("sensibilidad")
  )
)

obtener_ejercicio_laboratorio <- function(id) {
  for (ej in ejercicios_laboratorio) {
    if (ej$id == id) return(ej)
  }
  NULL
}

listar_ejercicios_laboratorio <- function() {
  vapply(ejercicios_laboratorio, function(ej) ej$id, character(1))
}