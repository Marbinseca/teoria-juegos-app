# =============================================================================
# Manifiesto del módulo 'ejercicios'
# =============================================================================

manifiesto <- list(
  id = "ejercicios",
  nombre = "Ejercicios",
  descripcion = "Motor global de ejercicios: resuelve, verifica y da feedback sobre ejercicios de todos los módulos.",
  version = "0.1.0",
  tipo = "herramienta",
  orden = 85,
  icono = "pencil-square",

  depende_de = character(),

  expone = c(
    "catalogo_ejercicios",
    "progreso_usuario",
    "verificador_ejercicios"
  ),

  consume = c(
    "ejercicio_resuelto",
    "ejercicio_seleccionado"
  ),

  publica = c(
    "ejercicio_seleccionado",
    "ejercicio_resuelto"
  ),

  secciones_ui = list(
    list(id = "catalogo", titulo = "Catálogo de Ejercicios", icono = "list"),
    list(id = "resolver", titulo = "Resolver", icono = "pencil-square"),
    list(id = "progreso", titulo = "Progreso", icono = "chart-bar"),
    list(id = "teoria", titulo = "Cómo resolver", icono = "book")
  ),

  teoria = c(
    "teoria/como_resolver.tex"
  ),

  ejercicios = character(),

  tests = c(
    "tests/test_verificador.R",
    "tests/test_comparadores.R"
  ),

  activo = TRUE
)