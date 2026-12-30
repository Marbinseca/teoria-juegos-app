# =============================================================================
# Tests de Folk Theorem
# =============================================================================

test_that("pagos_factibles del Dilema del Prisionero", {
  source("modulos/estaticos/motores/nash_puro.R")
  source("modulos/estaticos/motores/nash_mixto.R")
  source("modulos/estaticos/motores/minimax.R")
  source("modulos/repetidos/motores/folk_theorem.R")

  A <- matrix(c(3, 0, 5, 1), 2, byrow = TRUE)
  B <- matrix(c(3, 5, 0, 1), 2, byrow = TRUE)
  juego <- nuevo_juego_estatico(
    jugadores = c("J1", "J2"),
    estrategias = list(J1 = c("C", "D"), J2 = c("C", "D")),
    pagos = list(A, B)
  )

  factibles <- pagos_factibles(juego)
  expect_true(is.list(factibles))
  expect_equal(nrow(factibles$puntos), 4)
})

test_that("pago_minmax del Dilema del Prisionero", {
  source("modulos/estaticos/motores/minimax.R")
  source("modulos/repetidos/motores/folk_theorem.R")

  A <- matrix(c(3, 0, 5, 1), 2, byrow = TRUE)
  B <- matrix(c(3, 5, 0, 1), 2, byrow = TRUE)
  juego <- nuevo_juego_estatico(
    jugadores = c("J1", "J2"),
    estrategias = list(J1 = c("C", "D"), J2 = c("C", "D")),
    pagos = list(A, B)
  )

  mm <- pago_minmax(juego)
  expect_equal(length(mm), 2)
  expect_true(all(mm <= 1 + 1e-6))
})

test_that("folk_theorem devuelve vértices sostenibles", {
  source("modulos/estaticos/motores/minimax.R")
  source("modulos/repetidos/motores/folk_theorem.R")

  A <- matrix(c(3, 0, 5, 1), 2, byrow = TRUE)
  B <- matrix(c(3, 5, 0, 1), 2, byrow = TRUE)
  juego <- nuevo_juego_estatico(
    jugadores = c("J1", "J2"),
    estrategias = list(J1 = c("C", "D"), J2 = c("C", "D")),
    pagos = list(A, B)
  )

  res <- folk_theorem(juego, delta = 0.9)
  expect_true(is.list(res))
  expect_true(res$n_vertices_sostenibles >= 0)
})