# =============================================================================
# Manifiesto del módulo 'dinamicos'
# =============================================================================

manifiesto <- list(
  id = "dinamicos",
  nombre = "Juegos Dinámicos",
  descripcion = "Juegos en forma extensiva: inducción hacia atrás, SPE, PBE, Intuitive Criterion, D1/D2 y subastas.",
  version = "0.1.0",
  tipo = "seccion",
  orden = 40,
  icono = "sitemap",

  depende_de = character(),

  expone = c(
    "juego_dinamico_actual",
    "spe_resultado",
    "pbe_resultado"
  ),

  consume = c(
    "juego_seleccionado",
    "parametros_globales_cambiados"
  ),

  publica = c(
    "equilibrio_calculado",
    "teoria_renderizada"
  ),

  secciones_ui = list(
    list(id = "constructor", titulo = "Constructor / Árbol", icono = "pencil-square"),
    list(id = "spe", titulo = "SPE / Backward", icono = "sitemap"),
    list(id = "pbe", titulo = "PBE / Señalización", icono = "balance-scale"),
    list(id = "refinamientos", titulo = "Refinamientos", icono = "filter"),
    list(id = "subastas", titulo = "Subastas", icono = "gavel"),
    list(id = "teoria", titulo = "Teoría", icono = "book")
  ),

  teoria = c(
    "teoria/spe.tex",
    "teoria/pbe.tex",
    "teoria/refinamientos.tex",
    "teoria/subastas.tex"
  ),

  ejercicios = c(
    "ejercicios/biblioteca.R",
    "ejercicios/generador.R"
  ),

  tests = c(
    "tests/test_backward_induction.R",
    "tests/test_spe.R",
    "tests/test_pbe.R",
    "tests/test_refinamientos.R",
    "tests/test_integracion.R"
  ),

  activo = TRUE
)