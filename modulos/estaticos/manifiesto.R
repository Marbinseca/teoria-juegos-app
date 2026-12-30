# =============================================================================
# Manifiesto del módulo 'estaticos'
# =============================================================================

manifiesto <- list(
  id = "estaticos",
  nombre = "Juegos Estáticos",
  descripcion = "Juegos en forma normal: Nash puro y mixto, dominancia, racionalizabilidad, minimax y trembling hand perfect equilibrium.",
  version = "0.1.0",
  tipo = "seccion",
  orden = 30,
  icono = "th",

  depende_de = character(),

  expone = c(
    "juego_estatico_actual",
    "equilibrios_nash",
    "resultados_estaticos"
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
    list(id = "constructor", titulo = "Constructor / Matriz", icono = "pencil-square"),
    list(id = "resultados", titulo = "Resultados", icono = "calculator"),
    list(id = "visualizaciones", titulo = "Visualizaciones", icono = "bar-chart"),
    list(id = "teoria", titulo = "Teoría", icono = "book")
  ),

  teoria = c(
    "teoria/nash.tex",
    "teoria/dominancia.tex",
    "teoria/minimax.tex"
  ),

  ejercicios = c(
    "ejercicios/biblioteca.R",
    "ejercicios/generador.R"
  ),

  tests = c(
    "tests/test_nash.R",
    "tests/test_dominancia.R",
    "tests/test_minimax.R",
    "tests/test_integracion.R"
  ),

  activo = TRUE
)