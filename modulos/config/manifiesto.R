# =============================================================================
# Manifiesto del módulo 'config'
# =============================================================================

manifiesto <- list(
  id = "config",
  nombre = "Configuración",
  descripcion = "Visualización y ajuste de la configuración global, parámetros del sistema y estado de los módulos.",
  version = "0.1.0",
  tipo = "configuracion",
  orden = 900,
  icono = "gear",

  depende_de = character(),

  expone = c(
    "configuracion_global",
    "estado_modulos",
    "historial_eventos"
  ),

  consume = c(
    "modulo_cargado",
    "modulo_error",
    "parametros_globales_cambiados"
  ),

  publica = c(
    "parametros_globales_cambiados"
  ),

  secciones_ui = list(
    list(id = "config_global", titulo = "Configuración Global", icono = "sliders"),
    list(id = "estado_modulos", titulo = "Estado de Módulos", icono = "list-check"),
    list(id = "historial_eventos", titulo = "Historial de Eventos", icono = "clock-history")
  ),

  teoria = character(),
  ejercicios = character(),
  tests = c("tests/test_config.R"),

  activo = TRUE
)