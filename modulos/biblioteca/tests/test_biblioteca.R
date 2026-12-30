test_that("manifiesto de biblioteca es válido y está activo", {
  env <- new.env(parent = globalenv())
  source("modulos/biblioteca/manifiesto.R", local = env)
  m <- get("manifiesto", envir = env)
  expect_equal(m$id, "biblioteca")
  expect_true(isTRUE(m$activo))
})

test_that("cargar_catalogo devuelve los juegos", {
  source("modulos/biblioteca/catalogo/cargador.R")
  cat <- cargar_catalogo()
  expect_true(length(cat) >= 8)
  expect_true("dilema_prisionero" %in% names(cat))
})

test_that("construir_juego_desde_catalogo funciona para DP", {
  source("R/esquema_datos.R")
  source("modulos/biblioteca/catalogo/cargador.R")
  cat <- cargar_catalogo()
  j <- construir_juego_desde_catalogo(cat$dilema_prisionero)
  expect_true(inherits(j, "JuegoEstatico"))
})