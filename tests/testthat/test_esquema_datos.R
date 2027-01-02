test_that("el constructor valida juegos estáticos", {
  A <- matrix(c(1, 0, 0, 1), nrow = 2)
  B <- matrix(c(1, 0, 0, 1), nrow = 2)
  juego <- nuevo_juego_estatico(
    jugadores = c("J1", "J2"),
    estrategias = list(J1 = c("A", "B"), J2 = c("A", "B")),
    pagos = list(A, B)
  )

  expect_s3_class(juego, "JuegoEstatico")
  expect_identical(juego$tipo, "estatico")
})