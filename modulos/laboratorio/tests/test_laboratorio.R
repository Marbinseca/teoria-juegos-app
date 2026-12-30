test_that("manifiesto de laboratorio es válido y está activo", {
  env <- new.env(parent = globalenv())
  source("modulos/laboratorio/manifiesto.R", local = env)
  m <- get("manifiesto", envir = env)
  expect_equal(m$id, "laboratorio")
  expect_true(isTRUE(m$activo))
})

test_that("sensibilidad_pago devuelve data.frame", {
  source("modulos/estaticos/motores/nash_puro.R")
  source("modulos/estaticos/motores/nash_mixto.R")
  source("modulos/estaticos/motores/dominancia.R")
  source("modulos/laboratorio/analisis/sensibilidad.R")

  A <- matrix(c(3, 0, 5, 1), 2, byrow = TRUE)
  B <- matrix(c(3, 5, 0, 1), 2, byrow = TRUE)
  juego <- nuevo_juego_estatico(
    jugadores = c("J1", "J2"),
    estrategias = list(J1 = c("C", "D"), J2 = c("C", "D")),
    pagos = list(A, B)
  )

  res <- sensibilidad_pago(juego, 1, 1, 1, valores = seq(0, 6, by = 2))
  expect_true(is.data.frame(res))
  expect_equal(nrow(res), 4)
})

test_that("generar_escenarios_grid produce escenarios", {
  source("modulos/laboratorio/analisis/comparacion_escenarios.R")
  esc <- generar_escenarios_grid("Test", list(delta = c(0.5, 0.9)))
  expect_equal(length(esc), 2)
})