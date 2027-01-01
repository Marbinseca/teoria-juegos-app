test_that("el catálogo carga juegos sin metadatos corruptos", {
  catalogo <- cargar_catalogo()

  expect_true(length(catalogo) >= 14)
  expect_true(all(vapply(catalogo, function(j) nzchar(j$id), logical(1))))
})