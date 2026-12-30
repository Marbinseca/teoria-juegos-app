# =============================================================================
# UI del módulo 'evolutivos'
# =============================================================================

ui <- function(id) {
  ns <- NS(id)

  tagList(
    h2("Juegos Evolutivos", class = "mb-3"),
    p("Analiza la dinámica de replicador, la estabilidad evolutiva y el proceso de Moran.", class = "lead"),

    navset_card_tab(
      id = ns("tabs_evolutivos"),

      # --- Pestaña: Juego Base ---------------------------------------------
      nav_panel(
        title = "Juego Base",
        icon = icon("th"),

        fluidRow(
          column(4,
            div(class = "card mb-3",
              div(class = "card-body",
                h5("Configuración del juego", class = "card-title"),
                selectInput(
                  ns("plantilla"),
                  "Cargar plantilla",
                  choices = c(
                    "Halcón-Paloma" = "halcon_paloma",
                    "Coordinación" = "coordinacion",
                    "Bienes Públicos (3 est.)" = "bienes_publicos",
                    "RPS (3 est.)" = "rps"
                  ),
                  selected = "halcon_paloma"
                ),
                actionButton(ns("aplicar_plantilla"), "Aplicar plantilla",
                             class = "btn-primary w-100 mt-2"),
                hr(),
                numericInput(ns("t_max"), "Tiempo máximo (replicador):",
                             value = 50, min = 1, max = 500),
                numericInput(ns("n_puntos"), "Puntos de evaluación:",
                             value = 200, min = 50, max = 1000)
              )
            )
          ),
          column(8,
            div(class = "card mb-3",
              div(class = "card-body",
                h5("Matriz de pagos", class = "card-title"),
                uiOutput(ns("matriz_base"))
              )
            )
          )
        ),

        div(class = "card mb-3",
          div(class = "card-body",
            h5("Población inicial", class = "card-title"),
            uiOutput(ns("poblacion_inicial_ui")),
            actionButton(ns("inicializar"), "Inicializar simulación",
                         class = "btn-success mt-2")
          )
        )
      ),

      # --- Pestaña: Replicador ---------------------------------------------
      nav_panel(
        title = "Replicador",
        icon = icon("chart-line"),

        div(class = "card mb-3",
          div(class = "card-body",
            h5("Dinámica de replicador", class = "card-title"),
            p("Simula la evolución de las frecuencias de estrategias en el tiempo."),
            actionButton(ns("simular_replicador"), "Simular replicador",
                         class = "btn-success"),
            uiOutput(ns("res_replicador"))
          )
        ),

        div(class = "card mb-3",
          div(class = "card-body",
            h5("Trayectoria en el tiempo", class = "card-title"),
            plotly::plotlyOutput(ns("plot_replicador_tiempo"), height = "400px")
          )
        ),

        fluidRow(
          column(6,
            div(class = "card mb-3",
              div(class = "card-body",
                h5("Retrato de fase", class = "card-title"),
                plotly::plotlyOutput(ns("plot_retrato_fase"), height = "350px")
              )
            )
          ),
          column(6,
            div(class = "card mb-3",
              div(class = "card-body",
                h5("Simplex 3D (si aplica)", class = "card-title"),
                plotly::plotlyOutput(ns("plot_simplex_3d"), height = "350px")
              )
            )
          )
        ),

        div(class = "card mb-3",
          div(class = "card-body",
            h5("Replicador con mutación", class = "card-title"),
            p("Simula la dinámica de replicador con mutación uniforme."),
            actionButton(ns("simular_mutacion"), "Simular con mutación",
                         class = "btn-success"),
            plotly::plotlyOutput(ns("plot_mutacion"), height = "400px")
          )
        )
      ),

      # --- Pestaña: ESS ----------------------------------------------------
      nav_panel(
        title = "ESS",
        icon = icon("star"),

        div(class = "card mb-3",
          div(class = "card-body",
            h5("Estabilidad Evolutiva (ESS)", class = "card-title"),
            p("Identifica las estrategias evolutivamente estables del juego."),
            actionButton(ns("calcular_ess"), "Calcular ESS",
                         class = "btn-success"),
            uiOutput(ns("res_ess"))
          )
        ),

        div(class = "card mb-3",
          div(class = "card-body",
            h5("Cuencas de atracción", class = "card-title"),
            plotly::plotlyOutput(ns("plot_cuencas"), height = "450px")
          )
        )
      ),

      # --- Pestaña: Moran --------------------------------------------------
      nav_panel(
        title = "Moran",
        icon = icon("random"),

        fluidRow(
          column(4,
            div(class = "card mb-3",
              div(class = "card-body",
                h5("Parámetros del proceso de Moran", class = "card-title"),
                numericInput(ns("N_moran"), "Tamaño de población N:",
                             value = 100, min = 10, max = 1000),
                numericInput(ns("i_inicial"), "Individuos iniciales de tipo 1:",
                             value = 10, min = 1, max = 999),
                numericInput(ns("pasos_moran"), "Pasos:",
                             value = 5000, min = 100, max = 50000),
                actionButton(ns("simular_moran"), "Simular Moran",
                             class = "btn-success w-100 mt-2")
              )
            )
          ),
          column(8,
            div(class = "card mb-3",
              div(class = "card-body",
                h5("Trayectoria de Moran", class = "card-title"),
                plotly::plotlyOutput(ns("plot_moran"), height = "400px")
              )
            )
          )
        ),

        div(class = "card mb-3",
          div(class = "card-body",
            h5("Resumen de la simulación", class = "card-title"),
            uiOutput(ns("res_moran"))
          )
        ),

        div(class = "card",
          div(class = "card-body",
            h5("Probabilidad de fijación", class = "card-title"),
            numericInput(ns("n_sim_fijacion"), "Simulaciones:",
                         value = 100, min = 10, max = 1000),
            actionButton(ns("calcular_fijacion"), "Calcular probabilidad de fijación",
                         class = "btn-primary"),
            plotly::plotlyOutput(ns("plot_fijacion"), height = "350px")
          )
        )
      ),

      # --- Pestaña: Teoría -------------------------------------------------
      nav_panel(
        title = "Teoría",
        icon = icon("book"),

        navset_pill(
          id = ns("subtabs_teoria"),
          nav_panel("Replicador", uiOutput(ns("tex_replicador"))),
          nav_panel("ESS", uiOutput(ns("tex_ess"))),
          nav_panel("Moran", uiOutput(ns("tex_moran")))
        )
      ),

      # --- Pestaña: Ejercicios ---------------------------------------------
      nav_panel(
        title = "Ejercicios",
        icon = icon("pencil-square"),
        uiOutput(ns("ejercicios_evolutivos_ui"))
      )
    )
  )
}