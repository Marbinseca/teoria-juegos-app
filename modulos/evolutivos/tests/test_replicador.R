test_that("dinamica_replicador devuelve trayectoria", {
  source("modulos/estaticos/motores/nash_puro.R")
  source("modulos/evolutivos/motores/replicador.R")

  A <- matrix(c(2, 0, 1, 1), 2, byrow = TRUE)
  juego <- nuevo_juego_estatico(
    jugadores = c("J1", "J2"),
    estrategias = list(J1 = c("A", "B"), J2 = c("A", "B")),
    pagos = list(A, A)
  )
  je <- nuevo_juego_evolutivo_completo(
    juego,
    poblacion_inicial = list(A = 0.3, B = 0.7),
    proceso = "replicador"
  )
  res <- dinamica_replicador(je, t_max = 20)
  expect_true(is.list(res))
  expect_true(nrow(res$trayectoria) > 0)
  expect_equal(length(res$estado_final), 2)
})

test_that("puntos_fijos_replicador identifica puntos fijos", {
  source("modulos/evolutivos/motores/replicador.R")
  A <- matrix(c(2, 0, 1, 1), 2, byrow = TRUE)
  pf <- puntos_fijos_replicador(A)
  expect_true(length(pf) >= 2)  # al menos 2 puntos puros
})