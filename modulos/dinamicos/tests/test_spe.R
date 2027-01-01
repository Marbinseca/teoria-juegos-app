test_that("SPE verifica desviaciones en nodos sucesivos", {
  nodos <- list(
    nuevo_nodo_decision("raiz", 1, c("A", "B"), c("terminal_a", "terminal_b")),
    nuevo_nodo_terminal("terminal_a", c(1, 0)),
    nuevo_nodo_terminal("terminal_b", c(0, 1))
  )
  juego <- nuevo_juego_dinamico_completo(nodos, raiz = "raiz")
  perfil <- list(raiz = "A")

  expect_true(es_spe(juego, perfil))
})