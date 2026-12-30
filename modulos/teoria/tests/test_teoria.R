# =============================================================================
# Tests del módulo 'teoria'
# =============================================================================

test_that("manifiesto de teoria es válido", {
  env <- new.env(parent = globalenv())
  source("modulos/teoria/manifiesto.R", local = env)
  m <- get("manifiesto", envir = env)

  expect_equal(m$id, "teoria")
  expect_equal(m$tipo, "recurso")
  expect_true(length(m$teoria) >= 7)
})

test_that("todos los archivos .tex existen", {
  env <- new.env(parent = globalenv())
  source("modulos/teoria/manifiesto.R", local = env)
  m <- get("manifiesto", envir = env)

  for (archivo in m$teoria) {
    ruta <- file.path("modulos/teoria", archivo)
    expect_true(file.exists(ruta), info = paste("Falta:", ruta))
  }
})

test_that("ui de teoria devuelve un tagList", {
  env <- new.env(parent = globalenv())
  source("modulos/teoria/ui.R", local = env)
  ui_fn <- get("ui", envir = env)
  resultado <- ui_fn("teoria")
  expect_true(inherits(resultado, "shiny.tag.list") || inherits(resultado, "shiny.tag"))
})