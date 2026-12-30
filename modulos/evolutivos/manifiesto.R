# =============================================================================
# Manifiesto del módulo 'evolutivos'
# =============================================================================

manifiesto <- list(
  id = "evolutivos",
  nombre = "Juegos Evolutivos",
  descripcion = "Dinámica de replicador, estabilidad evolutiva (ESS), mutación-selección y proceso de Moran.",
  version = "0.1.0",
  tipo = "seccion",
  orden = 60,
  icono = "dna",

  depende_de = character(),

  expone = c(
    "juego_evolutivo_actual",
    "ess_resultado",
    "moran_resultado"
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
    list(id = "juego_base", titulo = "Juego Base", icono = "th"),
    list(id = "replicador", titulo = "Replicador", icono = "chart-line"),
    list(id = "ess", titulo = "ESS", icono = "star"),
    list(id = "moran", titulo = "Moran", icono = "random"),
    list(id = "teoria", titulo = "Teoría", icono = "book"),
    list(id = "ejercicios", titulo = "Ejercicios", icono = "pencil-square")
  ),

  teoria = c(
    "teoria/replicador.tex",
    "teoria/ess.tex",
    "teoria/moran.tex"
  ),

  ejercicios = c(
    "ejercicios/biblioteca.R",
    "ejercicios/generador.R"
  ),

  tests = c(
    "tests/test_replicador.R",
    "tests/test_ess.R",
    "tests/test_moran.R",
    "tests/test_integracion.R"
  ),

  activo = TRUE
)