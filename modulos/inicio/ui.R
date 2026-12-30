# =============================================================================
# UI del módulo 'inicio'
# =============================================================================

ui <- function(id) {
  ns <- NS(id)

  tagList(
    h2("Bienvenido a la Teoría de Juegos Avanzada", class = "mb-3"),
    p("Esta aplicación te permite explorar, construir y resolver juegos desde
       los fundamentos hasta los refinamientos más avanzados: equilibrio de Nash,
       SPE, PBE, Intuitive Criterion, D1/D2, Folk Theorem, dinámica de replicador
       y proceso de Moran.", class = "lead"),

    navset_card_tab(
      id = ns("tabs_inicio"),

      nav_panel(
        title = "Bienvenida",
        icon = icon("home"),
        uiOutput(ns("panel_bienvenida"))
      ),

      nav_panel(
        title = "Mapa Conceptual",
        icon = icon("sitemap"),
        uiOutput(ns("panel_mapa"))
      ),

      nav_panel(
        title = "Módulos Disponibles",
        icon = icon("th"),
        uiOutput(ns("panel_modulos"))
      ),

      nav_panel(
        title = "Introducción Teórica",
        icon = icon("book"),
        uiOutput(ns("panel_teoria"))
      )
    )
  )
}