test_that("el registro permite registrar y listar módulos", {
  inicializar_registro()

  registrar_modulo(list(
    id = "prueba",
    nombre = "Prueba",
    version = "1.0.0",
    tipo = "herramienta",
    activo = TRUE
  ))

  modulo <- obtener_modulo("prueba")
  expect_identical(modulo$id, "prueba")
  expect_identical(length(listar_modulos()), 1L)
})