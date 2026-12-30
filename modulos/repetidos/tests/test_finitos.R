# =============================================================================
# Tests de juegos repetidos finitos
# =============================================================================

test_that("repetidos_finitos juega Nash de etapa en cada período", {
  source("modulos/estaticos/motores/nash_puro.R")
  source("modulos/estaticos/motores/nash_mixto.R")
  source("modulos/repetidos/motores/repetidos_finitos.R")

  A <- matrix(c(3, 0, 5, 1), 2, byrow = TRUE)
  B <- matrix(c(3, 5, 0, 1), 2, byrow = TRUE)
  juego_base <- nuevo_juego_estatico(
    jugadores = c("J1", "J2"),
    estrategias = list(J1 = c("C", "D"), J2 = c("C", "D")),
    pagos = list(A, B)
  )

  juego_rep <- nuevo_juego_repetido_completo(
    juego_base, horizonte = "finito", delta = 0.9, T = 5
  )

  res <- repetidos_finitos(juego_rep)
  expect_true(is.list(res))
  expect_equal(res$T, 5)
  expect_true(!is.null(res$equilibrio))
})