test_that("el bus rechaza payloads incompletos", {
  vocabulario <- list(
    eventos = list(
      prueba = list(
        payload = list(valor = "number"),
        publicado_por = list("tests"),
        escuchado_por = list()
      )
    )
  )
  inicializar_bus(vocabulario)

  expect_false(publicar("prueba", list(), modulo_id = "tests"))
})