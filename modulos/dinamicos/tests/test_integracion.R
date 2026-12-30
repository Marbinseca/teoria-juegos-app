# =============================================================================
# Tests de integración del módulo 'dinamicos'
# =============================================================================

test_that("manifiesto de dinamicos es válido y está activo", {
  env <- new.env(parent = globalenv())
  source("modulos/dinamicos/manifiesto.R", local = env)
  m <- get("manifiesto", envir = env)

  expect_equal(m$id, "dinamicos")
  expect_true(isTRUE(m$activo))
  expect_true("equilibrio_calculado" %in% m$publica)
})

test_that("ui de dinamicos devuelve un tagList", {
  env <- new.env(parent = globalenv())
  source("modulos/dinamicos/ui.R", local = env)
  ui_fn <- get("ui", envir = env)
  resultado <- ui_fn("dinamicos")
  expect_true(inherits(resultado, "shiny.tag.list") || inherits(resultado, "shiny.tag"))
})

test_that("server de dinamicos es una función", {
  env <- new.env(parent = globalenv())
  source("modulos/dinamicos/server.R", local = env)
  server_fn <- get("server", envir = env)
  expect_true(is.function(server_fn))
})

test_that("flujo completo: Centipede -> SPE", {
  source("modulos/dinamicos/motores/backward_induction.R")
  source("modulos/dinamicos/motores/spe.R")

  nodos <- list(
    nuevo_nodo_decision("r", 1, c("A", "B"), list("t1", "n2")),
    nuevo_nodo_terminal("t1", c(1, 1)),
    nuevo_nodo_decision("n2", 2, c("C", "D"), list("t2", "t3")),
    nuevo_nodo_terminal("t2", c(2, 2)),
    nuevo_nodo_terminal("t3", c(3, 0))
  )
  juego <- nuevo_juego_dinamico_completo(nodos, raiz = "r")

  res <- backward_induction(juego)
  expect_equal(res$spe, "B")
  expect_equal(res$pagos, c(3, 0))
})