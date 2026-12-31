test_that("cargar_motores_modulo carga scripts de analisis", {
  source("R/carga_modulos.R")

  ruta <- tempfile("modulo_analisis_")
  dir.create(file.path(ruta, "analisis"), recursive = TRUE)
  writeLines("prueba_carga_analisis <- TRUE",
             file.path(ruta, "analisis", "prueba.R"))

  on.exit({
    if (exists("prueba_carga_analisis", envir = globalenv(), inherits = FALSE)) {
      rm("prueba_carga_analisis", envir = globalenv())
    }
    unlink(ruta, recursive = TRUE)
  }, add = TRUE)

  cargar_motores_modulo(list(.ruta = ruta))
  expect_true(get("prueba_carga_analisis", envir = globalenv()))
})
