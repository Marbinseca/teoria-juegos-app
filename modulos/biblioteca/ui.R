# =============================================================================
# UI del módulo 'biblioteca'
# =============================================================================

ui <- function(id) {
  ns <- NS(id)

  tagList(
    h2("Biblioteca de Juegos Clásicos", class = "mb-3"),
    p("Catálogo de juegos clásicos de la teoría de juegos. Selecciona uno para cargarlo en el módulo correspondiente.", class = "lead"),

    navset_card_tab(
      id = ns("tabs_biblioteca"),

      # --- Pestaña: Catálogo ----------------------------------------------
      nav_panel(
        title = "Catálogo",
        icon = icon("book"),

        fluidRow(
          column(3,
            div(class = "card mb-3",
              div(class = "card-body",
                h5("Filtros", class = "card-title"),
                selectInput(
                  ns("filtro_tipo"),
                  "Tipo de juego",
                  choices = c(
                    "Todos" = "todos",
                    "Estático" = "estatico",
                    "Dinámico" = "dinamico",
                    "Repetido" = "repetido",
                    "Evolutivo" = "evolutivo"
                  ),
                  selected = "todos"
                ),
                selectInput(
                  ns("filtro_tag"),
                  "Etiqueta",
                  choices = c("Todas" = "todas"),
                  selected = "todas"
                ),
                textInput(ns("buscar"), "Buscar por nombre:", value = "")
              )
            )
          ),
          column(9,
            uiOutput(ns("catalogo_ui"))
          )
        )
      ),

      # --- Pestaña: Teoría ------------------------------------------------
      nav_panel(
        title = "Teoría",
        icon = icon("book"),
        uiOutput(ns("tex_juegos_clasicos"))
      )
    )
  )
}