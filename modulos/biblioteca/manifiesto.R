# =============================================================================
# Manifiesto del módulo 'biblioteca'
# =============================================================================

manifiesto <- list(
  id = "biblioteca",
  nombre = "Biblioteca",
  descripcion = "Catálogo de juegos clásicos: Dilema del Prisionero, Halcón-Paloma, Batalla de Sexos, Matching Pennies, Ultimátum, Centipede, Entrada-Salida, Bienes Públicos.",
  version = "0.1.0",
  tipo = "recurso",
  orden = 70,
  icono = "book",

  depende_de = character(),

  expone = c(
    "catalogo_juegos",
    "juego_cargado"
  ),

  consume = c(
    "juego_seleccionado"
  ),

  publica = c(
    "juego_seleccionado"
  ),

  secciones_ui = list(
    list(id = "catalogo", titulo = "Catálogo", icono = "book"),
    list(id = "teoria", titulo = "Teoría", icono = "book")
  ),

  teoria = c(
    "teoria/juegos_clasicos.tex"
  ),

  ejercicios = c(
    "ejercicios/biblioteca.R"
  ),

  tests = c(
    "tests/test_biblioteca.R"
  ),

  activo = TRUE
)