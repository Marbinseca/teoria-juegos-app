# =============================================================================
# Tests de δ crítico
# =============================================================================

test_that("δ crítico para DP con grim trigger es 0.5", {
  source("modulos/repetidos/motores/delta_critico.R")

  A <- matrix(c(3, 0, 5, 1), 2, byrow = TRUE)
  B <- matrix(c(3, 5, 0, 1), 2, byrow = TRUE)
  juego <- nuevo_juego_estatico(
    jugadores = c("J1", "J2"),
    estrategias = list(J1 = c("C", "D"), J2 = c("C", "D")),
    pagos = list(A, B)
  )

  res <- delta_critico_grim(juego, c(1, 1), c(2, 2))
  expect_equal(res$delta_critico, 0.5, tolerance = 1e-6)
})

test_that("δ crítico óptimo <= δ crítico grim", {
  source("modulos/repetidos/motores/delta_critico.R")

  A <- matrix(c(3, 0, 5, 1), 2, byrow = TRUE)
  B <- matrix(c(3, 5, 0, 1), 2, byrow = TRUE)
  juego <- nuevo_juego_estatico(
    jugadores = c("J1", "J2"),
    estrategias = list(J1 = c("C", "D"), J2 = c("C", "D")),
    pagos = list(A, B)
  )

  res_grim <- delta_critico_grim(juego, c(1, 1), c(2, 2))
  res_opt <- delta_critico_optimo(juego, c(1, 1))
  expect_true(res_opt$delta_critico <= res_grim$delta_critico + 1e-6)
})