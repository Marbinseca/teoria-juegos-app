test_that("manifiesto de informe es válido y está activo", {
  env <- new.env(parent = globalenv())
  source("modulos/informe/manifiesto.R", local = env)
  m <- get("manifiesto", envir = env)
  expect_equal(m$id, "informe")
  expect_true(isTRUE(m$activo))
})

test_that("generar_html_informe produce HTML", {
  source("R/render_latex.R")
  source("modulos/informe/generacion/exportador.R")

  reiniciar_informe()
  html <- generar_html_informe()
  expect_true(grepl("<h1>Informe", html))
})

test_that("exportar_html escribe archivo", {
  source("R/render_latex.R")
  source("modulos/informe/generacion/exportador.R")

  reiniciar_informe()
  tmp <- tempfile(fileext = ".html")
  exportar_html(tmp)
  expect_true(file.exists(tmp))
  unlink(tmp)
})