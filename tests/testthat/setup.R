raiz_pruebas <- normalizePath(getwd())
if (basename(raiz_pruebas) == "testthat") {
  raiz_pruebas <- normalizePath(file.path(raiz_pruebas, "..", ".."))
}
setwd(raiz_pruebas)

for (archivo in c(
  "R/logger.R",
  "R/utilidades.R",
  "R/validaciones.R",
  "R/esquema_datos.R",
  "R/registro.R",
  "R/config_global.R",
  "R/bus_eventos.R",
  "R/carga_modulos.R",
  "modulos/estaticos/motores/nash_puro.R",
  "modulos/estaticos/motores/nash_mixto.R",
  "modulos/estaticos/motores/racionalizabilidad.R",
  "modulos/estaticos/motores/trembling_hand.R",
  "modulos/biblioteca/catalogo/cargador.R",
  "modulos/dinamicos/motores/backward_induction.R"
)) {
  source(file.path(raiz_pruebas, archivo), local = globalenv())
}

if (exists("cargar_configuracion", where = globalenv(), inherits = FALSE)) {
  cargar_configuracion(file.path(raiz_pruebas, "datos", "config"))
}
