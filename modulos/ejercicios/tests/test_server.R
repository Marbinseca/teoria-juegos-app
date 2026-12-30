test_that("el catálogo se actualiza al completar el autodescubrimiento", {
  source("app.R")
  expect_gt(length(listar_todos_ejercicios()), 0L)
  expect_true(is.function(agregar_teoria_informe))
  inicializar_registro_ejercicios()
  server_ejercicios <- cargar_server_modulo(obtener_modulo("ejercicios"))

  shiny::testServer(server_ejercicios, args = list(id = "ejercicios"), {
    expect_match(paste(as.character(output[["catalogo_ui"]]), collapse = " "),
                 "Nash puro en el Dilema del Prisionero")
  })
})
