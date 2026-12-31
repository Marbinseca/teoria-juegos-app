# =============================================================================
# UI del módulo 'ejercicios'
# =============================================================================

ui <- function(id) {
  ns <- NS(id)

  tagList(
    h2("Motor de Ejercicios", class = "mb-3"),
    p("Resuelve ejercicios de todos los módulos con verificación automática y feedback semántico.", class = "lead"),

    navset_card_tab(
      id = ns("tabs_ejercicios"),

      # --- Pestaña: Catálogo ----------------------------------------------
      nav_panel(
        title = "Catálogo de Ejercicios",
        icon = icon("list"),

        fluidRow(
          column(3,
            div(class = "card mb-3",
              div(class = "card-body",
                h5("Filtros", class = "card-title"),
                selectInput(ns("filtro_modulo"), "Módulo:",
                            choices = c("Todos" = "todos")),
                selectInput(ns("filtro_tipo"), "Tipo:",
                            choices = c("Todos" = "todos")),
                actionButton(ns("refrescar_catalogo"), "Refrescar",
                             class = "btn-primary w-100")
              )
            )
          ),
          column(9,
            uiOutput(ns("catalogo_ui"))
          )
        )
      ),

      # --- Pestaña: Resolver ----------------------------------------------
      nav_panel(
        title = "Resolver",
        icon = icon("pencil-square"),

        div(class = "card mb-3",
          div(class = "card-body",
            h5("Ejercicio seleccionado", class = "card-title"),
            selectizeInput(
              ns("ejercicio_sel"),
              "Elegir ejercicio:",
              choices = character(),
              width = "100%",
              options = list(dropdownParent = "body")
            ),
            uiOutput(ns("ejercicio_enunciado"))
          )
        ),

        div(class = "card mb-3",
          div(class = "card-body",
            h5("Tu respuesta", class = "card-title"),
            textInput(ns("respuesta"), "Respuesta:", value = ""),
            actionButton(ns("verificar"), "Verificar",
                         class = "btn-success"),
            actionButton(ns("mostrar_solucion"), "Mostrar solución",
                         class = "btn-secondary"),
            uiOutput(ns("feedback_ui"))
          )
        )
      ),

      # --- Pestaña: Progreso ----------------------------------------------
      nav_panel(
        title = "Progreso",
        icon = icon("chart-bar"),

        div(class = "card mb-3",
          div(class = "card-body",
            h5("Estadísticas de progreso", class = "card-title"),
            tableOutput(ns("tabla_progreso")),
            actionButton(ns("reiniciar_progreso"), "Reiniciar progreso",
                         class = "btn-warning")
          )
        )
      ),

      # --- Pestaña: Teoría ------------------------------------------------
      nav_panel(
        title = "Cómo resolver",
        icon = icon("book"),
        uiOutput(ns("tex_como_resolver"))
      )
    )
  )
}