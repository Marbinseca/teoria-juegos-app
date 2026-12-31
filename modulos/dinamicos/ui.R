# =============================================================================
# UI del módulo 'dinamicos'
# =============================================================================

ui <- function(id) {
  ns <- NS(id)

  tagList(
    h2("Juegos Dinámicos (Forma Extensiva)", class = "mb-3"),
    p("Construye o carga un árbol de juego, calcula SPE, PBE y refinamientos, y visualiza el camino de equilibrio.", class = "lead"),

    navset_card_tab(
      id = ns("tabs_dinamicos"),

      # --- Pestaña: Constructor / Árbol -----------------------------------
      nav_panel(
        title = "Constructor / Árbol",
        icon = icon("pencil-square"),

        fluidRow(
          column(5,
            div(class = "card mb-3",
              div(class = "card-body",
                h5("Plantillas de juegos dinámicos", class = "card-title"),
                selectInput(
                  ns("plantilla"),
                  "Cargar plantilla",
                  choices = c(
                    "Centipede simple" = "centipede",
                    "Ultimátum" = "ultimatum",
                    "Entrada-Salida" = "entrada_salida",
                    "Juego de coordinación dinámico" = "coordinacion_dinamica"
                  ),
                  selected = "centipede",
                  selectize = FALSE
                ),
                actionButton(ns("aplicar_plantilla"), "Aplicar plantilla",
                             class = "btn-primary w-100 mt-2")
              )
            )
          ),
          column(7,
            div(class = "card mb-3",
              div(class = "card-body",
                h5("Árbol de juego actual", class = "card-title"),
                visNetwork::visNetworkOutput(ns("arbol"), height = "500px")
              )
            )
          )
        ),

        div(class = "card",
          div(class = "card-body",
            h5("Detalles del juego", class = "card-title"),
            uiOutput(ns("detalles_juego"))
          )
        )
      ),

      # --- Pestaña: SPE / Backward ----------------------------------------
      nav_panel(
        title = "SPE / Backward",
        icon = icon("sitemap"),

        div(class = "card mb-3",
          div(class = "card-body",
            h5("Inducción hacia atrás", class = "card-title"),
            p("Calcula el equilibrio perfecto en subjuegos (SPE) mediante inducción hacia atrás."),
            actionButton(ns("calcular_spe"), "Calcular SPE",
                         class = "btn-success"),
            uiOutput(ns("res_spe"))
          )
        ),

        div(class = "card mb-3",
          div(class = "card-body",
            h5("Camino de equilibrio", class = "card-title"),
            visNetwork::visNetworkOutput(ns("arbol_spe"), height = "500px")
          )
        ),

        div(class = "card",
          div(class = "card-body",
            h5("Estrategias SPE y pagos", class = "card-title"),
            uiOutput(ns("tabla_spe")),
            plotly::plotlyOutput(ns("pagos_spe"), height = "300px")
          )
        )
      ),

      # --- Pestaña: PBE / Señalización ------------------------------------
      nav_panel(
        title = "PBE / Señalización",
        icon = icon("balance-scale"),

        div(class = "card mb-3",
          div(class = "card-body",
            h5("Juego de señalización", class = "card-title"),
            p("Configura un juego de señalización con tipos, mensajes y acciones del receptor."),
            selectInput(
              ns("plantilla_senalizacion"),
              "Plantilla de señalización",
              choices = c(
                "Mercado laboral (Spence)" = "spence",
                "Entrada-Salida con tipos" = "entrada_tipos"
              ),
              selectize = FALSE
            ),
            actionButton(ns("aplicar_senalizacion"), "Aplicar plantilla",
                         class = "btn-primary"),
            actionButton(ns("calcular_pbe"), "Calcular PBE",
                         class = "btn-success"),
            uiOutput(ns("estado_plantilla_pbe"))
          )
        ),

        div(class = "card mb-3",
          div(class = "card-body",
            h5("Resultados PBE", class = "card-title"),
            uiOutput(ns("res_pbe"))
          )
        ),

        div(class = "card",
          div(class = "card-body",
            h5("Creencias y estrategias", class = "card-title"),
            plotly::plotlyOutput(ns("plot_creencias"), height = "350px"),
            plotly::plotlyOutput(ns("plot_emisor"), height = "350px"),
            plotly::plotlyOutput(ns("plot_receptor"), height = "350px")
          )
        )
      ),

      # --- Pestaña: Refinamientos -----------------------------------------
      nav_panel(
        title = "Refinamientos",
        icon = icon("filter"),

        div(class = "card mb-3",
          div(class = "card-body",
            h5("Intuitive Criterion (Cho-Kreps)", class = "card-title"),
            p("Aplica el Intuitive Criterion al PBE seleccionado."),
            actionButton(ns("aplicar_ic"), "Aplicar Intuitive Criterion",
                         class = "btn-primary"),
            uiOutput(ns("res_ic"))
          )
        ),

        div(class = "card mb-3",
          div(class = "card-body",
            h5("Refinamiento D1", class = "card-title"),
            actionButton(ns("aplicar_d1"), "Aplicar D1", class = "btn-primary"),
            uiOutput(ns("res_d1"))
          )
        ),

        div(class = "card",
          div(class = "card-body",
            h5("Refinamiento D2", class = "card-title"),
            actionButton(ns("aplicar_d2"), "Aplicar D2", class = "btn-primary"),
            uiOutput(ns("res_d2"))
          )
        )
      ),

      # --- Pestaña: Subastas ----------------------------------------------
      nav_panel(
        title = "Subastas",
        icon = icon("gavel"),

        div(class = "card mb-3",
          div(class = "card-body",
            h5("Simulador de subastas", class = "card-title"),
            numericInput(ns("n_postores"), "Número de postores:", value = 3, min = 2, max = 10),
            numericInput(ns("n_simulaciones"), "Simulaciones:", value = 1000, min = 100, max = 10000),
            actionButton(ns("simular_subastas"), "Simular",
                         class = "btn-success")
          )
        ),

        fluidRow(
          column(6,
            div(class = "card mb-3",
              div(class = "card-body",
                h5("Subasta de primer precio", class = "card-title"),
                uiOutput(ns("res_subasta_primero"))
              )
            )
          ),
          column(6,
            div(class = "card mb-3",
              div(class = "card-body",
                h5("Subasta de segundo precio (Vickrey)", class = "card-title"),
                uiOutput(ns("res_subasta_segundo"))
              )
            )
          )
        )
      ),

      nav_panel(
        title = "Ejercicios",
        icon = icon("pencil-square"),
        uiOutput(ns("ejercicios_dinamicos_ui"))
      ),

      # --- Pestaña: Teoría ------------------------------------------------
      nav_panel(
        title = "Teoría",
        icon = icon("book"),

        navset_pill(
          id = ns("subtabs_teoria"),
          nav_panel("SPE", uiOutput(ns("tex_spe"))),
          nav_panel("PBE", uiOutput(ns("tex_pbe"))),
          nav_panel("Refinamientos", uiOutput(ns("tex_refinamientos"))),
          nav_panel("Subastas", uiOutput(ns("tex_subastas")))
        )
      )
    )
  )
}