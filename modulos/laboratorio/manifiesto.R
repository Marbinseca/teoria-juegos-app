# =============================================================================
# Manifiesto del módulo 'laboratorio'
# =============================================================================

manifiesto <- list(
  id = "laboratorio",
  nombre = "Laboratorio",
  descripcion = "Análisis de sensibilidad, comparación de escenarios y exploración paramétrica de juegos.",
  version = "0.1.0",
  tipo = "herramienta",
  orden = 80,
  icono = "flask",

  depende_de = character(),

  expone = c(
    "escenarios_comparados",
    "analisis_sensibilidad"
  ),

  consume = c(
    "juego_seleccionado",
    "equilibrio_calculado",
    "parametros_globales_cambiados"
  ),

  publica = c(
    "parametros_globales_cambiados",
    "teoria_renderizada"
  ),

  secciones_ui = list(
    list(id = "sensibilidad", titulo = "Sensibilidad", icono = "sliders"),
    list(id = "comparacion", titulo = "Comparación", icono = "columns"),
    list(id = "teoria", titulo = "Teoría", icono = "book")
  ),

  teoria = c(
    "teoria/sensibilidad.tex"
  ),

  ejercicios = c(
    "ejercicios/biblioteca.R"
  ),

  tests = c(
    "tests/test_laboratorio.R"
  ),

  activo = TRUE
)