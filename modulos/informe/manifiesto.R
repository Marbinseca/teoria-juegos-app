# =============================================================================
# Manifiesto del módulo 'informe'
# =============================================================================

manifiesto <- list(
  id = "informe",
  nombre = "Informe",
  descripcion = "Generación y exportación de informes con teoría, resultados, gráficos y ejercicios.",
  version = "0.1.0",
  tipo = "herramienta",
  orden = 95,
  icono = "file-pdf",

  depende_de = character(),

  expone = c(
    "informe_generado",
    "exportador_informes"
  ),

  consume = c(
    "juego_seleccionado",
    "equilibrio_calculado",
    "ejercicio_resuelto",
    "teoria_renderizada"
  ),

  publica = c(
    "informe_solicitado"
  ),

  secciones_ui = list(
    list(id = "configuracion", titulo = "Configuración", icono = "sliders"),
    list(id = "previsualizacion", titulo = "Previsualización", icono = "eye"),
    list(id = "exportar", titulo = "Exportar", icono = "download")
  ),

  teoria = c(
    "teoria/informe.tex"
  ),

  ejercicios = character(),

  tests = c(
    "tests/test_informe.R"
  ),

  activo = TRUE
)