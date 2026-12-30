test_that("simular_moran produce trayectoria válida", {
  source("modulos/evolutivos/motores/moran.R")
  A <- matrix(c(2, 0, 1, 1), 2, byrow = TRUE)
  res <- simular_moran(A, N = 20, i_inicial = 5, pasos = 500)
  expect_true(length(res$trayectoria) == 500)
  expect_true(res$estado_final >= 0 && res$estado_final <= 20)
})

test_that("simular_moran_multiestrategia produce trayectoria válida", {
  source("modulos/evolutivos/motores/moran.R")
  A <- matrix(c(2, 0, 0, 1), 2, byrow = TRUE)
  res <- simular_moran_multiestrategia(
    A, N = 20, frecuencias_iniciales = c(0.5, 0.5), pasos = 100
  )
  expect_true(nrow(res$trayectoria) == 100)
  expect_equal(sum(res$estado_final), 20)
})