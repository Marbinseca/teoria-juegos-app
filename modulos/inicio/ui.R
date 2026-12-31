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
        title = "Cómo empezar",
        icon = icon("question-circle"),
        tagList(
          p("Sigue estos recorridos para completar las tareas más comunes de la aplicación.",
            class = "lead"),
          fluidRow(
            column(6,
              div(class = "card h-100 mb-3",
                div(class = "card-body",
                  h4("Crear un juego y analizarlo"),
                  tags$ol(
                    tags$li("Abre Estáticos y entra en «Constructor / Matriz»."),
                    tags$li("Elige una plantilla y pulsa «Aplicar plantilla»."),
                    tags$li("Revisa o edita la matriz y pulsa «Calcular equilibrios» si quieres obtener Nash."),
                    tags$li("Abre Laboratorio. Confirma que «Juego actual» muestra el juego cargado."),
                    tags$li("En «Sensibilidad», elige el análisis y pulsa su botón de cálculo.")
                  ),
                  p("También puedes cargar un juego desde Biblioteca con el botón «Cargar juego» y luego abrir Laboratorio.")
                )
              )
            ),
            column(6,
              div(class = "card h-100 mb-3",
                div(class = "card-body",
                  h4("Calcular un PBE de señalización"),
                  tags$ol(
                    tags$li("Abre Dinámicos y entra en «PBE / Señalización»."),
                    tags$li("Elige una plantilla de señalización."),
                    tags$li("Pulsa «Aplicar plantilla» y revisa la confirmación con los tipos, mensajes y acciones."),
                    tags$li("Pulsa «Calcular PBE»; aplicar la plantilla y calcular el equilibrio son pasos separados."),
                    tags$li("Consulta el resultado y las gráficas en la misma pestaña.")
                  )
                )
              )
            )
          ),
          div(class = "alert alert-warning",
            h5("Si Laboratorio indica «No hay juego cargado»"),
            p("Vuelve a Estáticos, aplica una plantilla, o carga un juego en Biblioteca. Después regresa a Laboratorio y verifica el recuadro «Juego actual».")
          ),
          div(class = "alert alert-secondary",
            h5("Comparar escenarios en Laboratorio"),
            tags$ol(
              tags$li("En «Comparación», selecciona el tipo de escenario y pulsa «Generar escenarios»."),
              tags$li("Asegúrate de tener cargado un juego estático."),
              tags$li("Pulsa «Comparar escenarios» para ver la tabla y el gráfico.")
            )
          )
        )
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