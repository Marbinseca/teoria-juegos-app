# =============================================================================
# Manifiesto del módulo 'inicio'
# =============================================================================

manifiesto <- list(
  id = "inicio",
  nombre = "Inicio",
  descripcion = "Guía de bienvenida, mapa conceptual de la teoría de juegos y navegación general.",
  version = "0.1.0",
  tipo = "seccion",
  orden = 10,
  icono = "home",

  depende_de = character(),

  expone = c(
    "guia_bienvenida",
    "mapa_conceptual",
    "guia_rapida"
  ),

  consume = c(
    "modulo_cargado",
    "modulo_error"
  ),

  publica = c(
    "navegacion_cambiada"
  ),

  secciones_ui = list(
  list(id = "bienvenida", titulo = "Bienvenida", icono = "hand-point-right"),
  list(id = "guia_rapida", titulo = "Cómo empezar", icono = "question-circle"),
  list(id = "mapa", titulo = "Mapa Conceptual", icono = "sitemap"),
  list(id = "modulos_disponibles", titulo = "Módulos Disponibles", icono = "th"),
  list(id = "teoria_intro", titulo = "Introducción Teórica", icono = "book")
  ),

  teoria = c(
    "teoria/introduccion.tex"
  ),

  ejercicios = c(
    "ejercicios/biblioteca.R"
  ),

  tests = c(
    "tests/test_inicio.R"
  ),

  activo = TRUE
)