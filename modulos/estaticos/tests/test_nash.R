# =============================================================================
# Tests del motor de Nash puro
# =============================================================================

test_that("Dilema del Prisionero tiene (D,D) como único Nash puro", {
  # Matriz de pagos: J1 filas (C, D), J2 columnas (C, D)
  # (C,C)=(3,3), (C,D)=(0,5), (D,C)=(5,0), (D,D)=(1,1)
  A <- matrix(c(3, 0, 5, 1), nrow = 2, byrow = TRUE)
  B <- matrix(c(3, 5, 0, 1), nrow = 2, byrow = TRUE)
  juego <- nuevo_juego_estatico(
    jugadores = c("J1", "J2"),
    estrategias = list(J1 = c("C", "D"), J2 = c("C", "D")),
    pagos = list(A, B)
  )

  res <- nash_puro(juego)
  expect_equal(length(res), 1)
  expect_equal(res[[1]]$perfil, c(2L, 2L))
  expect_equal(res[[1]]$etiquetas, c("D", "D"))
})

test_that("Batalla de Sexos tiene dos Nash puros", {
  # (Opera, Opera)=(2,1), (Opera, Box)=(0,0), (Box, Opera)=(0,0), (Box, Box)=(1,2)
  A <- matrix(c(2, 0, 0, 1), nrow = 2, byrow = TRUE)
  B <- matrix(c(1, 0, 0, 2), nrow = 2, byrow = TRUE)
  juego <- nuevo_juego_estatico(
    jugadores = c("J1", "J2"),
    estrategias = list(J1 = c("O", "B"), J2 = c("O", "B")),
    pagos = list(A, B)
  )

  res <- nash_puro(juego)
  expect_equal(length(res), 2)
})

test_that("Matching Pennies no tiene Nash puro", {
  # (H,H)=(1,-1), (H,T)=(-1,1), (T,H)=(-1,1), (T,T)=(1,-1)
  A <- matrix(c(1, -1, -1, 1), nrow = 2, byrow = TRUE)
  B <- -A
  juego <- nuevo_juego_estatico(
    jugadores = c("J1", "J2"),
    estrategias = list(J1 = c("H", "T"), J2 = c("H", "T")),
    pagos = list(A, B)
  )

  res <- nash_puro(juego)
  expect_equal(length(res), 0)
})

test_that("Nash mixto general encuentra equilibrios de soporte parcial", {
  A <- matrix(c(1, 1, 0,
                0, 0, 1), nrow = 2, byrow = TRUE)
  B <- matrix(c(1, 0, 0,
                0, 1, 1), nrow = 2, byrow = TRUE)
  juego <- nuevo_juego_estatico(
    jugadores = c("J1", "J2"),
    estrategias = list(J1 = c("A", "B"), J2 = c("X", "Y", "Z")),
    pagos = list(A, B)
  )

  res <- nash_mixto_general(juego)
  expect_true(length(res) >= 1)
  expect_true(all(vapply(res, function(eq) {
    abs(sum(eq$sigma_j1) - 1) < 1e-5 &&
      abs(sum(eq$sigma_j2) - 1) < 1e-5
  }, logical(1))))
})