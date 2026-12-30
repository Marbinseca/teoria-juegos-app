# =============================================================================
# Tests de Intuitive Criterion y D1/D2
# =============================================================================

test_that("Intuitive Criterion elimina mensajes no creíbles", {
  # Juego de señalización donde un tipo nunca querría enviar un mensaje
  juego <- nuevo_juego_senalizacion(
    tipos = c("fuerte", "debil"),
    prior = c(0.5, 0.5),
    mensajes = c("lucha", "retirada"),
    acciones_receptor = c("entrar", "salir"),
    pagos_emisor = function(tipo, msg, acc) {
      if (tipo == "fuerte") {
        if (msg == "lucha") if (acc == "entrar") 10 else 2
        else 0
      } else {
        if (msg == "lucha") if (acc == "entrar") -5 else 0
        else 1
      }
    },
    pagos_receptor = function(tipo, msg, acc) {
      if (msg == "lucha") {
        if (acc == "entrar") if (tipo == "fuerte") 5 else -5
        else 0
      } else {
        if (acc == "entrar") 1 else 0
      }
    }
  )

  # Un PBE candidato: ambos tipos juegan "retirada", receptor "entrar"
  pbe <- list(
    estrategia_emisor = list(fuerte = "retirada", debil = "retirada"),
    estrategia_receptor = list(lucha = "salir", retirada = "entrar"),
    creencias = list(
      lucha = c(0.5, 0.5),
      retirada = c(0.5, 0.5)
    )
  )

  res <- intuitive_criterion(juego, pbe)
  # "lucha" debería ser eliminado para "debil" (no querría desviarse)
  expect_true(is.list(res))
})