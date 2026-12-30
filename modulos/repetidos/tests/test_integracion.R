# =============================================================================
# Tests de integración del módulo 'repetidos'
# =============================================================================

test_that("manifiesto de repetidos es válido y está activo", {
  env <- new.env(parent = globalenv())
  source("modulos/repetidos/manifiesto.R", local = env)
  m <- get("manifiesto", envir = env)

  expect_equal(m$id, "repetidos")
  expect_true(isTRUE(m$activo))
  expect_true("equilibrio_calculado" %in% m$publica)
})

test_that("ui de repetidos devuelve un tagList", {
  env <- new.env(parent = globalenv())
  source("modulos/repetidos/ui.R", local = env)
  ui_fn <- get("ui", envir = env)
  resultado <- ui_fn("repetidos")
  expect_true(inherits(resultado, "shiny.tag.list") || inherits(resultado, "shiny.tag"))
})

test_that("server de repetidos es una función", {
  env <- new.env(parent = globalenv())
  source("modulos/repetidos/server.R", local = env)
  server_fn <- get("server", envir = env)
  expect_true(is.function(server_fn))
})

test_that("flujo completo: DP -> δ crítico", {
  source("modulos/estaticos/motores/nash_puro.R")
  source("modulos/estaticos/motores/nash_mixto.R")
  source("modulos/estaticos/motores/minimax.R")
  source("modulos/repetidos/motores/delta_critico.R")

  A <- matrix(c(3, 0, 5, 1), 2, byrow = TRUE)
  B <- matrix(c(3, 5, 0, 1), 2, byrow = TRUE)
  juego <- nuevo_juego_estatico(
    jugadores = c("J1", "J2"),
    estrategias = list(J1 = c("C", "D"), J2 = c("C", "D")),
    pagos = list(A, B)
  )

  res <- delta_critico_grim(juego, c(1, 1), c(2, 2))
  expect_equal(res$delta_critico, 0.5, tolerance = 1e-6)
})