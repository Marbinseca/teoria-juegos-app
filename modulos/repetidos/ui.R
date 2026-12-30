# =============================================================================
# UI del módulo 'repetidos'
# =============================================================================

ui <- function(id) {
  ns <- NS(id)

  tagList(
    h2("Juegos Repetidos", class = "mb-3"),
    p("Analiza la sostenibilidad de la cooperación, el Folk Theorem y las estrategias de castigo.", class = "lead"),

    navset_card_tab(
      id = ns("tabs_repetidos"),

      # --- Pestaña: Juego Base ---------------------------------------------
      nav_panel(
        title = "Juego Base",
        icon = icon("th"),

        fluidRow(
          column(4,
            div(class = "card mb-3",
              div(class = "card-body",
                h5("Configuración del juego base", class = "card-title"),
                selectInput(
                  ns("plantilla_base"),
                  "Cargar plantilla",
                  choices = c(
                    "Dilema del Prisionero" = "dilema_prisionero",
                    "Halcón-Paloma" = "halcon_paloma",
                    "Batalla de Sexos" = "batalla_sexos",
                    "Juego de Coordinación" = "coordinacion"
                  ),
                  selected = "dilema_prisionero"
                ),
                actionButton(ns("aplicar_base"), "Aplicar plantilla",
                             class = "btn-primary w-100 mt-2"),
                hr(),
                numericInput(ns("delta"), "Factor de descuento δ:",
                             value = 0.9, min = 0.01, max = 0.99, step = 0.01),
                selectInput(ns("horizonte"), "Horizonte:",
                            choices = c("Infinito" = "infinito",
                                        "Finito" = "finito"),
                            selected = "infinito"),
                conditionalPanel(
                  condition = sprintf("input['%s'] == 'finito'", ns("horizonte")),
                  numericInput(ns("T"), "Número de períodos T:",
                               value = 10, min = 1, max = 100, step = 1)
                )
              )
            )
          ),
          column(8,
            div(class = "card mb-3",
              div(class = "card-body",
                h5("Matriz de pagos del juego base", class = "card-title"),
                uiOutput(ns("matriz_base"))
              )
            )
          )
        )
      ),

      # --- Pestaña: Folk Theorem -------------------------------------------
      nav_panel(
        title = "Folk Theorem",
        icon = icon("balance-scale"),

        div(class = "card mb-3",
          div(class = "card-body",
            h5("Región de pagos sostenibles", class = "card-title"),
            p("La envolvente convexa de pagos factibles intersectada con el conjunto de pagos que dominan el minmax."),
            actionButton(ns("calcular_folk"), "Calcular Folk Theorem",
                         class = "btn-success"),
            uiOutput(ns("res_folk"))
          )
        ),

        div(class = "card mb-3",
          div(class = "card-body",
            h5("Visualización de la región", class = "card-title"),
            plotly::plotlyOutput(ns("plot_region"), height = "500px")
          )
        ),

        div(class = "card",
          div(class = "card-body",
            h5("Minmax y pagos de Nash de la etapa", class = "card-title"),
            uiOutput(ns("res_minmax"))
          )
        )
      ),

      # --- Pestaña: δ Crítico ----------------------------------------------
      nav_panel(
        title = "δ Crítico",
        icon = icon("calculator"),

        div(class = "card mb-3",
          div(class = "card-body",
            h5("Cálculo de δ crítico", class = "card-title"),
            p("Selecciona un perfil de cooperación y un perfil de castigo para calcular el δ mínimo que sostiene la cooperación."),
            selectInput(ns("perfil_coop_j1"), "Estrategia J1 (cooperación):", choices = NULL),
            selectInput(ns("perfil_coop_j2"), "Estrategia J2 (cooperación):", choices = NULL),
            selectInput(ns("perfil_cast_j1"), "Estrategia J1 (castigo):", choices = NULL),
            selectInput(ns("perfil_cast_j2"), "Estrategia J2 (castigo):", choices = NULL),
            actionButton(ns("calcular_delta"), "Calcular δ crítico",
                         class = "btn-success")
          )
        ),

        fluidRow(
          column(6,
            div(class = "card mb-3",
              div(class = "card-body",
                h5("Resultado δ crítico (grim trigger)", class = "card-title"),
                uiOutput(ns("res_delta_grim"))
              )
            )
          ),
          column(6,
            div(class = "card mb-3",
              div(class = "card-body",
                h5("Código penal óptimo (Abreu)", class = "card-title"),
                uiOutput(ns("res_delta_optimo"))
              )
            )
          )
        ),

        div(class = "card mb-3",
          div(class = "card-body",
            h5("δ crítico por perfil de cooperación", class = "card-title"),
            plotly::plotlyOutput(ns("plot_delta_critico"), height = "400px")
          )
        ),

        div(class = "card",
          div(class = "card-body",
            h5("Heatmap de estabilidad", class = "card-title"),
            plotly::plotlyOutput(ns("plot_heatmap"), height = "400px")
          )
        )
      ),

      # --- Pestaña: Simulación ---------------------------------------------
      nav_panel(
        title = "Simulación",
        icon = icon("play-circle"),

        fluidRow(
          column(4,
            div(class = "card mb-3",
              div(class = "card-body",
                h5("Estrategias", class = "card-title"),
                selectInput(ns("est_j1"), "Estrategia J1:",
                            choices = c(
                              "Grim trigger" = "grim",
                              "Tit-for-tat" = "tft",
                              "Siempre cooperar" = "siempre_coop",
                              "Siempre desertar" = "siempre_def"
                            )),
                selectInput(ns("est_j2"), "Estrategia J2:",
                            choices = c(
                              "Grim trigger" = "grim",
                              "Tit-for-tat" = "tft",
                              "Siempre cooperar" = "siempre_coop",
                              "Siempre desertar" = "siempre_def"
                            )),
                numericInput(ns("T_sim"), "Períodos a simular:",
                             value = 20, min = 1, max = 100, step = 1),
                actionButton(ns("simular"), "Simular",
                             class = "btn-success w-100 mt-2")
              )
            )
          ),
          column(8,
            div(class = "card mb-3",
              div(class = "card-body",
                h5("Trayectoria de pagos", class = "card-title"),
                plotly::plotlyOutput(ns("plot_trayectoria"), height = "400px")
              )
            )
          )
        ),

        div(class = "card mb-3",
          div(class = "card-body",
            h5("Trayectoria de acciones", class = "card-title"),
            plotly::plotlyOutput(ns("plot_acciones"), height = "300px")
          )
        ),

        div(class = "card",
          div(class = "card-body",
            h5("Resumen de la simulación", class = "card-title"),
            uiOutput(ns("res_simulacion"))
          )
        )
      ),

      # --- Pestaña: Teoría -------------------------------------------------
      nav_panel(
        title = "Teoría",
        icon = icon("book"),

        navset_pill(
          id = ns("subtabs_teoria"),
          nav_panel("Folk Theorem", uiOutput(ns("tex_folk"))),
          nav_panel("Friedman", uiOutput(ns("tex_friedman"))),
          nav_panel("Abreu", uiOutput(ns("tex_abreu")))
        )
      ),

      # --- Pestaña: Ejercicios ---------------------------------------------
      nav_panel(
        title = "Ejercicios",
        icon = icon("pencil-square"),
        uiOutput(ns("ejercicios_repetidos_ui"))
      )
    )
  )
}