test_that("verificar_ejercicio funciona con DP", {
  source("R/esquema_datos.R")
  source("modulos/estaticos/motores/nash_puro.R")
  source("modulos/ejercicios/motor/verificador.R")

  ej <- list(
    id = "test_1",
    tipo = "estatico",
    enunciado = "Test",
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
    solucion = function(j) "(D, D)",
    comparador = function(r, s) toupper(gsub("\\s+", "", r)) == toupper(gsub("\\s+", "", s)),
    feedback = function(c, r, s) if (c) "Correcto" else "Incorrecto"
  )

  res <- verificar_ejercicio(ej, "(D, D)")
  expect_true(res$correcto)
})

test_that("verificar_ejercicio admite soluciones sin argumento juego", {
  source("modulos/ejercicios/motor/verificador.R")

  ej <- list(
    id = "test_sin_juego",
    solucion = function() TRUE,
    comparador = function(respuesta, solucion) {
      identical(respuesta, "sí") && isTRUE(solucion)
    },
    feedback = function(correcto, respuesta, solucion) {
      if (correcto) "Correcto" else "Incorrecto"
    }
  )

  res <- verificar_ejercicio(ej, "sí")
  expect_true(res$correcto)
  expect_true(res$solucion)
})

test_that("el registro asigna un título a ejercicios que no lo declaran", {
  source("R/logger.R")
  source("modulos/ejercicios/motor/registro_ejercicios.R")
  inicializar_registro_ejercicios()

  registrar_ejercicios(list(list(id = "sin_titulo")), "test")

  expect_identical(obtener_ejercicio("sin_titulo")$titulo, "sin_titulo")
})