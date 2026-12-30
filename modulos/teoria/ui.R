# =============================================================================
# UI del módulo 'teoria'
# =============================================================================

ui <- function(id) {
  ns <- NS(id)

  tagList(
    h2("Teoría de Juegos", class = "mb-3"),
    p("Teoría completa en LaTeX, renderizada con MathJax.", class = "lead"),

    navset_card_tab(
      id = ns("tabs_teoria"),

      nav_panel(title = "Conceptos Básicos", icon = icon("book"),
                uiOutput(ns("tex_conceptos_basicos"))),

      nav_panel(title = "Forma Normal", icon = icon("table"),
                uiOutput(ns("tex_forma_normal"))),

      nav_panel(title = "Forma Extensiva", icon = icon("sitemap"),
                uiOutput(ns("tex_forma_extensiva"))),

      nav_panel(title = "Equilibrio de Nash", icon = icon("balance-scale"),
                uiOutput(ns("tex_nash"))),

      nav_panel(title = "Refinamientos", icon = icon("filter"),
                uiOutput(ns("tex_refinamientos"))),

      nav_panel(title = "Juegos Repetidos", icon = icon("repeat"),
                uiOutput(ns("tex_repetidos"))),

      nav_panel(title = "Juegos Evolutivos", icon = icon("dna"),
                uiOutput(ns("tex_evolutivos")))
    )
  )
}