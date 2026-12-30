# =============================================================================
# generador.R
# Generador paramétrico de ejercicios para 'repetidos'.
# =============================================================================

generar_ejercicio_delta <- function(semilla = NULL) {
  if (!is.null(semilla)) set.seed(semilla)

  # Generar matriz del Dilema del Prisionero con parámetros aleatorios
  T_val <- sample(4:8, 1)
  R_val <- sample(2:4, 1)
  P_val <- sample(0:2, 1)
  S_val <- sample(0:1, 1)

  # Asegurar T > R > P > S
  if (!(T_val > R_val && R_val > P_val && P_val > S_val)) {
    T_val <- 6; R_val <- 3; P_val <- 1; S_val <- 0
  }

  A <- matrix(c(R_val, S_val, T_val, P_val), 2, byrow = TRUE)
  B <- matrix(c(R_val, T_val, S_val, P_val), 2, byrow = TRUE)

  juego <- nuevo_juego_estatico(
    jugadores = c("J1", "J2"),
    estrategias = list(J1 = c("C", "D"), J2 = c("C", "D")),
    pagos = list(A, B)
  )

  list(
    id = paste0("gen_delta_", paste(sample(letters, 6, replace = TRUE), collapse = "")),
    tipo = "repetido",
    titulo = "δ crítico (generado)",
    enunciado = sprintf(
      paste0("Dado el Dilema del Prisionero con $T=%g, R=%g, P=%g, S=%g$, ",
             "¿cuál es el δ crítico para sostener la cooperación con grim trigger? ",
             "Responde con un número."),
      T_val, R_val, P_val, S_val
    ),
    tipo_respuesta = "numerica",
    juego = juego,
    solucion = function(j) delta_critico_grim(j, c(1, 1), c(2, 2))$delta_critico,
    comparador = function(respuesta, solucion) {
      iguales_numericos(as.numeric(respuesta), solucion, tol = 1e-3)
    },
    feedback = function(correcto, respuesta, solucion) {
      if (correcto) sprintf("Correcto. δ crítico = %.3f.", solucion)
      else sprintf("Incorrecto. Tu respuesta: %s. Pista: (T-R)/(T-P).", respuesta)
    },
    teoria_relacionada = c("folk_theorem")
  )
}