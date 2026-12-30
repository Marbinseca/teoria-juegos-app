# =============================================================================
# Tests de PBE
# =============================================================================

test_that("Juego de señalización simple: PBE pooling", {
  # Emisor tiene tipos "bueno" (prior 0.5) y "malo" (prior 0.5)
  # Mensajes: "alta", "baja"
  # Receptor: acciones "invertir", "no_invertir"
  # Pagos:
  #   Emisor bueno: alta -> invertir: 10, no: 0; baja -> invertir: 5, no: 5
  #   Emisor malo: alta -> invertir: -5, no: 0; baja -> invertir: 0, no: 0
  #   Receptor: bueno+alta+invertir: 5; bueno+alta+no: 0;
  #             malo+alta+invertir: -5; malo+alta+no: 0;
  #             bueno+baja+invertir: 3; bueno+baja+no: 3;
  #             malo+baja+invertir: -1; malo+baja+no: 0
  juego <- nuevo_juego_senalizacion(
    tipos = c("bueno", "malo"),
    prior = c(0.5, 0.5),
    mensajes = c("alta", "baja"),
    acciones_receptor = c("invertir", "no_invertir"),
    pagos_emisor = function(tipo, msg, acc) {
      if (tipo == "bueno") {
        if (msg == "alta") if (acc == "invertir") 10 else 0
        else if (acc == "invertir") 5 else 5
      } else {
        if (msg == "alta") if (acc == "invertir") -5 else 0
        else if (acc == "invertir") 0 else 0
      }
    },
    pagos_receptor = function(tipo, msg, acc) {
      if (msg == "alta") {
        if (acc == "invertir") if (tipo == "bueno") 5 else -5
        else 0
      } else {
        if (acc == "invertir") if (tipo == "bueno") 3 else -1
        else if (tipo == "bueno") 3 else 0
      }
    }
  )

  res <- encontrar_pbe(juego)
  expect_true(res$n_pbe >= 1)
})