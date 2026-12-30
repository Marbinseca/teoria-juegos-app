# =============================================================================
# Tests del motor de dominancia
# =============================================================================

test_that("Dilema del Prisionero: D domina estrictamente a C", {
  A <- matrix(c(3, 0, 5, 1), nrow = 2, byrow = TRUE)
  B <- matrix(c(3, 5, 0, 1), nrow = 2, byrow = TRUE)
  juego <- nuevo_juego_estatico(
    jugadores = c("J1", "J2"),
    estrategias = list(J1 = c("C", "D"), J2 = c("C", "D")),
    pagos = list(A, B)
  )

  expect_true(domina_estrictamente(juego, 1, 2, 1))
  expect_false(domina_estrictamente(juego, 1, 1, 2))
})

test_that("Eliminación iterativa reduce el DP a (D,D)", {
  A <- matrix(c(3, 0, 5, 1), nrow = 2, byrow = TRUE)
  B <- matrix(c(3, 5, 0, 1), nrow = 2, byrow = TRUE)
  juego <- nuevo_juego_estatico(
    jugadores = c("J1", "J2"),
    estrategias = list(J1 = c("C", "D"), J2 = c("C", "D")),
    pagos = list(A, B)
  )

  res <- eliminacion_iterativa_dominadas(juego, "estricta")
  expect_equal(length(res$juego_reducido$estrategias$J1), 1)
  expect_equal(length(res$juego_reducido$estrategias$J2), 1)
  expect_equal(res$juego_reducido$estrategias$J1, "D")
  expect_equal(res$juego_reducido$estrategias$J2, "D")
})