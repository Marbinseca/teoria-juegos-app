# =============================================================================
# Manifiesto del módulo 'teoria'
# =============================================================================

manifiesto <- list(
  id = "teoria",
  nombre = "Teoría",
  descripcion = "Teoría completa de juegos en LaTeX: conceptos básicos, forma normal, forma extensiva, Nash, refinamientos, juegos repetidos y evolutivos.",
  version = "0.1.0",
  tipo = "recurso",
  orden = 20,
  icono = "book",

  depende_de = character(),

  expone = c(
    "teoria_completa",
    "latex_renderizado"
  ),

  consume = c(
    "juego_seleccionado"
  ),

  publica = c(
    "teoria_renderizada"
  ),

  secciones_ui = list(
    list(id = "conceptos_basicos", titulo = "Conceptos Básicos", icono = "book"),
    list(id = "forma_normal", titulo = "Forma Normal", icono = "table"),
    list(id = "forma_extensiva", titulo = "Forma Extensiva", icono = "sitemap"),
    list(id = "nash", titulo = "Equilibrio de Nash", icono = "balance-scale"),
    list(id = "refinamientos", titulo = "Refinamientos", icono = "filter"),
    list(id = "repetidos", titulo = "Juegos Repetidos", icono = "repeat"),
    list(id = "evolutivos", titulo = "Juegos Evolutivos", icono = "dna")
  ),

  teoria = c(
    "teoria/conceptos_basicos.tex",
    "teoria/forma_normal.tex",
    "teoria/forma_extensiva.tex",
    "teoria/equilibrio_nash.tex",
    "teoria/refinamientos.tex",
    "teoria/juegos_repetidos.tex",
    "teoria/juegos_evolutivos.tex"
  ),

  ejercicios = c(
    "ejercicios/biblioteca.R"
  ),

  tests = c(
    "tests/test_teoria.R"
  ),

  activo = TRUE
)