# =============================================================================
# biblioteca.R
# Ejercicios curados del módulo 'evolutivos'.
# =============================================================================

ejercicios_evolutivos <- list(

  list(
    id = "evo_01_ess_halcon_paloma",
    tipo = "evolutivo",
    titulo = "ESS en Halcón-Paloma",
    enunciado = paste0(
      "En el juego Halcón-Paloma con $A = \\begin{pmatrix} -2 & 4 \\\\ 0 & 1 \\end{pmatrix}$, ",
      "¿cuál es la probabilidad de Halcón en la ESS mixta? ",
      "Responde con un número entre 0 y 1."
    ),
    tipo_respuesta = "numerica",
    construir_juego = function() {
      nuevo_juego_estatico(
        jugadores = c("J1", "J2"),
        estrategias = list(J1 = c("H", "P"), J2 = c("H", "P")),
        pagos = list(
          matrix(c(-2, 4, 0, 1), 2, byrow = TRUE),
          matrix(c(-2, 0, 4, 1), 2, byrow = TRUE)
        )
      )
    },
    solucion = function(juego) {
      A <- matriz_pagos_evolutiva(juego)
      ess <- encontrar_ess(A)
      if (length(ess$ess_mixtas) > 0) ess$ess_mixtas[[1]]$x[1] else NA
    },
    comparador = function(respuesta, solucion) {
      iguales_numericos(as.numeric(respuesta), solucion, tol = 1e-3)
    },
    feedback = function(correcto, respuesta, solucion) {
      if (correcto) sprintf("Correcto. Probabilidad de Halcón = %.3f.", solucion)
      else sprintf("Incorrecto. Tu respuesta: %s. Pista: resuelve A x = c*1 con sum(x)=1.", respuesta)
    },
    teoria_relacionada = c("ess")
  ),

  list(
    id = "evo_02_ess_pura",
    tipo = "evolutivo",
    titulo = "ESS pura en juego de coordinación",
    enunciado = paste0(
      "En un juego de coordinación con $A = \\begin{pmatrix} 2 & 0 \\\\ 0 & 1 \\end{pmatrix}$, ",
      "¿cuántas ESS puras hay? Responde con un número entero."
    ),
    tipo_respuesta = "numerica",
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
      A <- matriz_pagos_evolutiva(juego)
      ess <- encontrar_ess(A)
      length(ess$ess_puras)
    },
    comparador = function(respuesta, solucion) {
      iguales_numericos(as.numeric(respuesta), solucion, tol = 1e-6)
    },
    feedback = function(correcto, respuesta, solucion) {
      if (correcto) sprintf("Correcto. Hay %d ESS puras: (A, A) y (B, B).", solucion)
      else sprintf("Incorrecto. Tu respuesta: %s. Pista: verifica ambas estrategias puras.", respuesta)
    },
    teoria_relacionada = c("ess")
  ),

  list(
    id = "evo_03_moran_fijacion",
    tipo = "evolutivo",
    titulo = "Probabilidad de fijación en Moran",
    enunciado = paste0(
      "En un proceso de Moran con población neutra ($r = 1$) de tamaño $N = 10$, ",
      "¿cuál es la probabilidad de fijación de un mutante? Responde con un número."
    ),
    tipo_respuesta = "numerica",
    construir_juego = function() NULL,
    solucion = function(juego) 1/10,
    comparador = function(respuesta, solucion) {
      iguales_numericos(as.numeric(respuesta), solucion, tol = 1e-3)
    },
    feedback = function(correcto, respuesta, solucion) {
      if (correcto) "Correcto. En neutralidad, la probabilidad de fijación es 1/N."
      else sprintf("Incorrecto. Tu respuesta: %s. Pista: 1/N = 0.1.", respuesta)
    },
    teoria_relacionada = c("moran")
  )
)

obtener_ejercicio_evolutivo <- function(id) {
  for (ej in ejercicios_evolutivos) {
    if (ej$id == id) return(ej)
  }
  NULL
}

listar_ejercicios_evolutivos <- function() {
  vapply(ejercicios_evolutivos, function(ej) ej$id, character(1))
}