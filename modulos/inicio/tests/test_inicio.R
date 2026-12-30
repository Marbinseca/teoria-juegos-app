# =============================================================================
# Tests del módulo 'inicio'
# =============================================================================

test_that("manifiesto de inicio es válido", {
  env <- new.env(parent = globalenv())
  source("modulos/inicio/manifiesto.R", local = env)
  m <- get("manifiesto", envir = env)

  expect_equal(m$id, "inicio")
  expect_equal(m$tipo, "seccion")
  expect_true(is.numeric(m$orden))
  expect_true(length(m$secciones_ui) >= 1)
})

test_that("ui de inicio devuelve un tagList", {
  env <- new.env(parent = globalenv())
  source("modulos/inicio/ui.R", local = env)
  ui_fn <- get("ui", envir = env)
  resultado <- ui_fn("inicio")
  expect_true(inherits(resultado, "shiny.tag.list") || inherits(resultado, "shiny.tag"))
})

test_that("server de inicio es una función", {
  env <- new.env(parent = globalenv())
  source("modulos/inicio/server.R", local = env)
  server_fn <- get("server", envir = env)
  expect_true(is.function(server_fn))
})

test_that("teoría de inicio existe y no está vacía", {
  ruta <- "modulos/inicio/teoria/introduccion.tex"
  expect_true(file.exists(ruta))
  contenido <- readLines(ruta, warn = FALSE)
  expect_true(length(contenido) > 10)
})