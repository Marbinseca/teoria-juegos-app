# =============================================================================
# UI del módulo 'estaticos'
# =============================================================================

ui <- function(id) {
  ns <- NS(id)

  tagList(
    h2("Juegos Estáticos (Forma Normal)", class = "mb-3"),
    p("Construye o carga un juego, calcula equilibrios y visualiza la estructura estratégica.", class = "lead"),

    navset_card_tab(
      id = ns("tabs_estaticos"),

      # --- Pestaña: Constructor / Matriz ----------------------------------
      nav_panel(
        title = "Constructor / Matriz",
        icon = icon("pencil-square"),

        fluidRow(
          column(4,
            div(class = "card mb-3",
              div(class = "card-body",
                h5("Configuración del juego", class = "card-title"),
                selectInput(
                  ns("plantilla"),
                  "Cargar plantilla",
                  choices = c(
                    "Personalizado" = "personalizado",
                    "Dilema del Prisionero" = "dilema_prisionero",
                    "Halcón-Paloma" = "halcon_paloma",
                    "Batalla de Sexos" = "batalla_sexos",
                    "Matching Pennies" = "matching_pennies",
                    "Juego de Coordinación" = "coordinacion"
                  ),
                  selected = "dilema_prisionero"
                ),
                numericInput(ns("n_est_j1"), "Estrategias J1:", value = 2, min = 2, max = 5, step = 1),
                numericInput(ns("n_est_j2"), "Estrategias J2:", value = 2, min = 2, max = 5, step = 1),
                actionButton(ns("aplicar_plantilla"), "Aplicar plantilla",
                             class = "btn-primary w-100 mt-2")
              )
            )
          ),
          column(8,
            div(class = "card mb-3",
              div(class = "card-body",
                h5("Matriz de pagos editable", class = "card-title"),
                p("Edita los pagos directamente en la tabla. Cada celda tiene el formato (pago J1, pago J2)."),
                uiOutput(ns("matriz_editable")),
                actionButton(ns("calcular"), "Calcular equilibrios",
                             class = "btn-success mt-3")
              )
            )
          )
        ),

        div(class = "card",
          div(class = "card-body",
            h5("Matriz actual (vista previa)", class = "card-title"),
            uiOutput(ns("matriz_preview"))
          )
        )
      ),

      # --- Pestaña: Resultados --------------------------------------------
      nav_panel(
        title = "Resultados",
        icon = icon("calculator"),

        fluidRow(
          column(6,
            div(class = "card mb-3",
              div(class = "card-body",
                h5("Equilibrios de Nash puros", class = "card-title"),
                uiOutput(ns("res_nash_puro"))
              )
            )
          ),
          column(6,
            div(class = "card mb-3",
              div(class = "card-body",
                h5("Equilibrios de Nash mixtos", class = "card-title"),
                uiOutput(ns("res_nash_mixto"))
              )
            )
          )
        ),

        fluidRow(
          column(6,
            div(class = "card mb-3",
              div(class = "card-body",
                h5("Dominancia y eliminación iterativa", class = "card-title"),
                uiOutput(ns("res_dominancia"))
              )
            )
          ),
          column(6,
            div(class = "card mb-3",
              div(class = "card-body",
                h5("Minimax (suma cero)", class = "card-title"),
                uiOutput(ns("res_minimax"))
              )
            )
          )
        ),

        div(class = "card mb-3",
          div(class = "card-body",
            h5("Racionalizabilidad", class = "card-title"),
            uiOutput(ns("res_racionalizabilidad"))
          )
        ),

        div(class = "card",
          div(class = "card-body",
            h5("Trembling hand perfect equilibrium", class = "card-title"),
            uiOutput(ns("res_trembling_hand"))
          )
        )
      ),

      # --- Pestaña: Visualizaciones ---------------------------------------
      nav_panel(
        title = "Visualizaciones",
        icon = icon("bar-chart"),

        div(class = "card mb-3",
          div(class = "card-body",
            h5("Matriz de pagos (heatmap)", class = "card-title"),
            plotly::plotlyOutput(ns("plot_matriz"), height = "400px")
          )
        ),

        div(class = "card mb-3",
          div(class = "card-body",
            h5("Simplex 2D (estrategias mixtas)", class = "card-title"),
            plotly::plotlyOutput(ns("plot_simplex_2d"), height = "450px")
          )
        ),

        div(class = "card mb-3",
          div(class = "card-body",
            h5("Grafo de mejor respuesta", class = "card-title"),
            plotly::plotlyOutput(ns("plot_mejor_respuesta"), height = "450px")
          )
        )
      ),

      # --- Pestaña: Teoría ------------------------------------------------
      nav_panel(
        title = "Teoría",
        icon = icon("book"),

        navset_pill(
          id = ns("subtabs_teoria"),
          nav_panel("Nash", uiOutput(ns("tex_nash"))),
          nav_panel("Dominancia", uiOutput(ns("tex_dominancia"))),
          nav_panel("Minimax", uiOutput(ns("tex_minimax")))
        )
      ),
        nav_panel(
          title = "Ejercicios",
          icon = icon("pencil-square"),
          uiOutput(ns("ejercicios_estaticos_ui"))
      )
    )
  )
}