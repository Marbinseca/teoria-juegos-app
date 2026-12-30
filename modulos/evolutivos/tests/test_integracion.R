test_that("manifiesto de evolutivos es válido y está activo", {
  env <- new.env(parent = globalenv())
  source("modulos/evolutivos/manifiesto.R", local = env)
  m <- get("manifiesto", envir = env)

  expect_equal(m$id, "evolutivos")
  expect_true(isTRUE(m$activo))
  expect_true("equilibrio_calculado" %in% m$publica)
})

test_that("ui de evolutivos devuelve un tagList", {
  env <- new.env(parent = globalenv())
  source("modulos/evolutivos/ui.R", local = env)
  ui_fn <- get("ui", envir = env)
  resultado <- ui_fn("evolutivos")
  expect_true(inherits(resultado, "shiny.tag.list") || inherits(resultado, "shiny.tag"))
})

test_that("server de evolutivos es una función", {
  env <- new.env(parent = globalenv())
  source("modulos/evolutivos/server.R", local = env)
  server_fn <- get("server", envir = env)
  expect_true(is.function(server_fn))
})

test_that("flujo completo: Halcón-Paloma -> ESS", {
  source("modulos/evolutivos/motores/ess.R")
  A <- matrix(c(-2, 4, 0, 1), 2, byrow = TRUE)
  ess <- encontrar_ess(A)
  expect_true(ess$n_ess >= 1)
})