# =============================================================================
# UI del módulo 'laboratorio'
# =============================================================================

ui <- function(id) {
  ns <- NS(id)

  tagList(
    h2("Laboratorio de Parámetros", class = "mb-3"),
    p("Analiza la sensibilidad de los equilibrios a cambios paramétricos y compara escenarios.", class = "lead"),

    div(class = "card mb-3",
      div(class = "card-body",
        h5("Juego actual", class = "card-title"),
        uiOutput(ns("juego_actual_info"))
      )
    ),

    navset_card_tab(
      id = ns("tabs_laboratorio"),

      # --- Pestaña: Sensibilidad ------------------------------------------
      nav_panel(
        title = "Sensibilidad",
        icon = icon("sliders"),

        fluidRow(
          column(5,
            div(class = "card mb-3",
              div(class = "card-body",
                h5("Tipo de análisis", class = "card-title"),
                selectInput(
                  ns("tipo_analisis"),
                  "Análisis",
                  choices = c(
                    "Sensibilidad de un pago" = "pago",
                    "Sensibilidad de delta (repetidos)" = "delta",
                    "Sensibilidad de mutación (evolutivos)" = "mutacion"
                  ),
                  selected = "pago",
                  selectize = FALSE
                )
              )
            )
          ),
          column(7,
            conditionalPanel(
              condition = sprintf("input['%s'] == 'pago'", ns("tipo_analisis")),
              div(class = "card mb-3",
                div(class = "card-body",
                  h5("Parámetros del pago", class = "card-title"),
                  numericInput(ns("pago_jugador"), "Jugador (1 o 2):", value = 1, min = 1, max = 2),
                  numericInput(ns("pago_fila"), "Fila:", value = 1, min = 1, max = 5),
                  numericInput(ns("pago_col"), "Columna:", value = 1, min = 1, max = 5),
                  numericInput(ns("pago_min"), "Valor mínimo:", value = -5),
                  numericInput(ns("pago_max"), "Valor máximo:", value = 10),
                  numericInput(ns("pago_paso"), "Paso:", value = 0.5, min = 0.1),
                  actionButton(ns("calcular_sensibilidad_pago"),
                               "Calcular sensibilidad",
                               class = "btn-success")
                )
              )
            ),
            conditionalPanel(
              condition = sprintf("input['%s'] == 'delta'", ns("tipo_analisis")),
              div(class = "card mb-3",
                div(class = "card-body",
                  h5("Parámetros de delta", class = "card-title"),
                  p("Se analiza la sostenibilidad de la cooperación con grim trigger."),
                  actionButton(ns("calcular_sensibilidad_delta"),
                               "Calcular sensibilidad",
                               class = "btn-success")
                )
              )
            ),
            conditionalPanel(
              condition = sprintf("input['%s'] == 'mutacion'", ns("tipo_analisis")),
              div(class = "card mb-3",
                div(class = "card-body",
                  h5("Parámetros de mutación", class = "card-title"),
                  p("Se analiza el efecto de la tasa de mutación en la dinámica de replicador."),
                  actionButton(ns("calcular_sensibilidad_mutacion"),
                               "Calcular sensibilidad",
                               class = "btn-success")
                )
              )
            )
          )
        ),

        div(class = "card mb-3",
          div(class = "card-body",
            h5("Resultados del análisis", class = "card-title"),
            uiOutput(ns("res_sensibilidad"))
          )
        ),

        div(class = "card mb-3",
          div(class = "card-body",
            h5("Gráfico de sensibilidad", class = "card-title"),
            plotly::plotlyOutput(ns("plot_sensibilidad"), height = "400px")
          )
        )
      ),

      # --- Pestaña: Comparación -------------------------------------------
      nav_panel(
        title = "Comparación",
        icon = icon("columns"),

        fluidRow(
          column(4,
            div(class = "card mb-3",
              div(class = "card-body",
                h5("Configurar escenarios", class = "card-title"),
                selectInput(
                  ns("tipo_escenario"),
                  "Tipo de escenario",
                  choices = c(
                    "Delta (repetidos)" = "delta",
                    "Mutación (evolutivos)" = "mutacion",
                    "Pago (estáticos)" = "pago"
                  ),
                  selected = "delta",
                  selectize = FALSE
                ),
                actionButton(ns("generar_escenarios"),
                             "Generar escenarios",
                             class = "btn-primary w-100"),
                actionButton(ns("comparar"),
                             "Comparar escenarios",
                             class = "btn-success w-100 mt-2")
              )
            )
          ),
          column(8,
            div(class = "card mb-3",
              div(class = "card-body",
                h5("Resultados de la comparación", class = "card-title"),
                uiOutput(ns("res_comparacion"))
              )
            )
          )
        ),

        div(class = "card mb-3",
          div(class = "card-body",
            h5("Tabla comparativa", class = "card-title"),
            tableOutput(ns("tabla_comparacion"))
          )
        ),

        div(class = "card mb-3",
          div(class = "card-body",
            h5("Gráfico comparativo", class = "card-title"),
            plotly::plotlyOutput(ns("plot_comparacion"), height = "400px")
          )
        )
      ),

      # --- Pestaña: Teoría ------------------------------------------------
      nav_panel(
        title = "Teoría",
        icon = icon("book"),
        uiOutput(ns("tex_sensibilidad"))
      )
    )
  )
}