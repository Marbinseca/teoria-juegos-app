ui <- function(id) {
  ns <- NS(id)
  tagList(
    h2("Configuración del Sistema", class = "mb-3"),
    navset_card_tab(
      id = ns("tabs_config"),
      nav_panel("Configuración Global", icon = icon("sliders"),
                uiOutput(ns("panel_config_global"))),
      nav_panel("Estado de Módulos", icon = icon("list-check"),
                uiOutput(ns("panel_estado_modulos"))),
      nav_panel("Historial de Eventos", icon = icon("clock-history"),
                uiOutput(ns("panel_historial_eventos")))
    )
  )
}