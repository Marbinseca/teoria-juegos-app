# =============================================================================
# Tests de optimal penal codes
# =============================================================================

test_that("optimal_penal_code encuentra castigo óptimo", {
  source("modulos/repetidos/motores/delta_critico.R")
  source("modulos/repetidos/motores/optimal_penal_codes.R")

  A <- matrix(c(3, 0, 5, 1), 2, byrow = TRUE)
  B <- matrix(c(3, 5, 0, 1), 2, byrow = TRUE)
  juego <- nuevo_juego_estatico(
    jugadores = c("J1", "J2"),
    estrategias = list(J1 = c("C", "D"), J2 = c("C", "D")),
    pagos = list(A, B)
  )

  res <- optimal_penal_code(juego, c(1, 1))
  expect_true(is.list(res))
  expect_true(res$delta_critico_optimo <= 0.5 + 1e-6)
})