# =============================================================================
# Tests del motor minimax
# =============================================================================

test_that("Minimax 2x2 de suma cero: Matching Pennies", {
  A <- matrix(c(1, -1, -1, 1), nrow = 2, byrow = TRUE)
  B <- -A
  juego <- nuevo_juego_estatico(
    jugadores = c("J1", "J2"),
    estrategias = list(J1 = c("H", "T"), J2 = c("H", "T")),
    pagos = list(A, B)
  )

  expect_true(es_suma_cero(juego))
  res <- minimax(juego)
  expect_equal(res$valor, 0, tolerance = 1e-8)
  expect_equal(res$estrategia_j1, c(0.5, 0.5), tolerance = 1e-8)
  expect_equal(res$estrategia_j2, c(0.5, 0.5), tolerance = 1e-8)
})

test_that("Minimax 2x2: valor correcto", {
  A <- matrix(c(3, -1, -2, 4), nrow = 2, byrow = TRUE)
  res <- minimax_2x2(A)
  # valor = (3*4 - (-1)*(-2)) / (3 + 4 - (-1) - (-2)) = (12-2)/10 = 1
  expect_equal(res$valor, 1, tolerance = 1e-8)
})