# =============================================================================
# Manifiesto del módulo 'repetidos'
# =============================================================================

manifiesto <- list(
  id = "repetidos",
  nombre = "Juegos Repetidos",
  descripcion = "Juegos repetidos: Folk Theorem, δ crítico, optimal penal codes, cooperación y paradoja de la cadena.",
  version = "0.1.0",
  tipo = "seccion",
  orden = 50,
  icono = "repeat",

  depende_de = character(),

  expone = c(
    "juego_repetido_actual",
    "folk_theorem_resultado",
    "delta_critico_resultado"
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
    list(id = "folk", titulo = "Folk Theorem", icono = "balance-scale"),
    list(id = "delta", titulo = "δ Crítico", icono = "calculator"),
    list(id = "simulacion", titulo = "Simulación", icono = "play-circle"),
    list(id = "teoria", titulo = "Teoría", icono = "book"),
    list(id = "ejercicios", titulo = "Ejercicios", icono = "pencil-square")
  ),

  teoria = c(
    "teoria/folk_theorem.tex",
    "teoria/friedman.tex",
    "teoria/abreu.tex"
  ),

  ejercicios = c(
    "ejercicios/biblioteca.R",
    "ejercicios/generador.R"
  ),

  tests = c(
    "tests/test_folk.R",
    "tests/test_delta.R",
    "tests/test_penal_codes.R",
    "tests/test_finitos.R",
    "tests/test_integracion.R"
  ),

  activo = TRUE
)