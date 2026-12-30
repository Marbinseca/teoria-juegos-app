test_that("es_ess_pura identifica ESS puras", {
  source("modulos/evolutivos/motores/ess.R")

  # Juego de coordinación: (A, A) es ESS
  A <- matrix(c(2, 0, 0, 1), 2, byrow = TRUE)
  expect_true(es_ess_pura(A, 1))
  expect_true(es_ess_pura(A, 2))
})

test_that("encontrar_ess devuelve lista de ESS", {
  source("modulos/evolutivos/motores/ess.R")
  A <- matrix(c(2, 0, 0, 1), 2, byrow = TRUE)
  ess <- encontrar_ess(A)
  expect_true(ess$n_ess >= 2)
})