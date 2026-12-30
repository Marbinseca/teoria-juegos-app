test_that("comparar_numerico funciona", {
  source("modulos/ejercicios/motor/comparadores.R")
  expect_true(comparar_numerico("0.5", 0.5))
  expect_false(comparar_numerico("0.6", 0.5))
})

test_that("comparar_booleano funciona", {
  source("modulos/ejercicios/motor/comparadores.R")
  expect_true(comparar_booleano("sí", TRUE))
  expect_true(comparar_booleano("no", FALSE))
  expect_false(comparar_booleano("sí", FALSE))
})

test_that("comparar_estructural funciona", {
  source("modulos/ejercicios/motor/comparadores.R")
  expect_true(comparar_estructural("(D, D)", c("(D,D)")))
  expect_false(comparar_estructural("(C, C)", c("(D,D)")))
})