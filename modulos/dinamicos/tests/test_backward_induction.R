# =============================================================================
# Tests de inducción hacia atrás
# =============================================================================

test_that("Centipede simple: inducción hacia atrás", {
  # Árbol: J1 elige A (terminal: 1, 1) o B (J2 elige C: 2, 2 o D: 3, 0)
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
  expect_equal(res$camino, c("B", "D"))
})

test_that("Ultimátum simple: inducción hacia atrás", {
  # J1 ofrece (5,5) o (9,1); J2 acepta o rechaza
  nodos <- list(
    nuevo_nodo_decision("r", 1, c("justa", "injusta"), list("n_justa", "n_injusta")),
    nuevo_nodo_decision("n_justa", 2, c("aceptar", "rechazar"), list("t1", "t2")),
    nuevo_nodo_terminal("t1", c(5, 5)),
    nuevo_nodo_terminal("t2", c(0, 0)),
    nuevo_nodo_decision("n_injusta", 2, c("aceptar", "rechazar"), list("t3", "t4")),
    nuevo_nodo_terminal("t3", c(9, 1)),
    nuevo_nodo_terminal("t4", c(0, 0))
  )
  juego <- nuevo_juego_dinamico_completo(nodos, raiz = "r")

  res <- backward_induction(juego)
  expect_equal(res$spe, "injusta")
  expect_equal(res$pagos, c(9, 1))
})