# =============================================================================
# UI del módulo 'informe'
# =============================================================================

ui <- function(id) {
  ns <- NS(id)

  tagList(
    h2("Generación de Informes", class = "mb-3"),
    p("Configura, previsualiza y exporta un informe con la teoría, resultados y ejercicios.", class = "lead"),

    navset_card_tab(
      id = ns("tabs_informe"),

      # --- Pestaña: Configuración -----------------------------------------
      nav_panel(
        title = "Configuración",
        icon = icon("sliders"),

        div(class = "card mb-3",
          div(class = "card-body",
            h5("Secciones a incluir", class = "card-title"),
            checkboxInput(ns("sec_juego"), "Juego analizado", value = TRUE),
            checkboxInput(ns("sec_equilibrios"), "Equilibrios calculados", value = TRUE),
            checkboxInput(ns("sec_teoria"), "Teoría", value = TRUE),
            checkboxInput(ns("sec_ejercicios"), "Ejercicios resueltos", value = TRUE),
            actionButton(ns("actualizar_informe"), "Actualizar informe",
                         class = "btn-primary")
          )
        ),

        div(class = "card mb-3",
          div(class = "card-body",
            h5("Estado actual del informe", class = "card-title"),
            uiOutput(ns("estado_informe"))
          )
        )
      ),

      # --- Pestaña: Previsualización --------------------------------------
      nav_panel(
        title = "Previsualización",
        icon = icon("eye"),

        div(class = "card mb-3",
          div(class = "card-body",
            h5("Previsualización HTML", class = "card-title"),
            uiOutput(ns("preview_informe"))
          )
        )
      ),

      # --- Pestaña: Exportar ----------------------------------------------
      nav_panel(
        title = "Exportar",
        icon = icon("download"),

        div(class = "card mb-3",
          div(class = "card-body",
            h5("Formato de exportación", class = "card-title"),
            selectInput(ns("formato"), "Formato:",
                        choices = setNames(
                          obtener_clave("informe.formatos", c("html", "latex", "pdf")),
                          toupper(obtener_clave("informe.formatos", c("html", "latex", "pdf")))
                        )),
            textInput(ns("nombre_archivo"), "Nombre del archivo:",
                      value = "informe_teoria_juegos"),
            actionButton(ns("exportar"), "Exportar",
                         class = "btn-success"),
            uiOutput(ns("res_exportacion"))
          )
        )
      )
    )
  )
}