# =============================================================================
# Tests del módulo 'config'
# =============================================================================

test_that("manifiesto de config es válido", {
  env <- new.env(parent = globalenv())
  source("modulos/config/manifiesto.R", local = env)
  m <- get("manifiesto", envir = env)

  expect_equal(m$id, "config")
  expect_equal(m$tipo, "configuracion")
  expect_true("parametros_globales_cambiados" %in% m$publica)
})

test_that("ui de config devuelve un tagList", {
  env <- new.env(parent = globalenv())
  source("modulos/config/ui.R", local = env)
  ui_fn <- get("ui", envir = env)
  resultado <- ui_fn("config")
  expect_true(inherits(resultado, "shiny.tag.list") || inherits(resultado, "shiny.tag"))
})

test_that("server de config es una función", {
  env <- new.env(parent = globalenv())
  source("modulos/config/server.R", local = env)
  server_fn <- get("server", envir = env)
  expect_true(is.function(server_fn))
})