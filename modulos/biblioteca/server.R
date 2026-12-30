# =============================================================================
# Server del módulo 'biblioteca'
# =============================================================================

server <- function(id) {
  moduleServer(id, function(input, output, session) {

    # --- Estado reactivo ---------------------------------------------------
    catalogo <- reactiveVal(NULL)

    # --- Cargar catálogo al iniciar ----------------------------------------
    observe({
      if (is.null(catalogo())) {
        cat <- cargar_catalogo()
        catalogo(cat)

        # Actualizar filtro de etiquetas
        tags <- etiquetas_catalogo(cat)
        updateSelectInput(session, "filtro_tag",
                          choices = c("Todas" = "todas", setNames(tags, tags)))
      }
    })

    # --- Catálogo filtrado -------------------------------------------------
    catalogo_filtrado <- reactive({
      cat <- catalogo()
      if (is.null(cat)) return(list())
      cat <- filtrar_por_tipo(cat, input$filtro_tipo)
      cat <- filtrar_por_etiqueta(cat, input$filtro_tag)
      cat <- buscar_en_catalogo(cat, input$buscar)
      cat
    })

    # --- UI del catálogo ---------------------------------------------------
    output$catalogo_ui <- renderUI({
      cat <- catalogo_filtrado()
      if (length(cat) == 0) {
        return(div(class = "alert alert-info", "No hay juegos que coincidan con los filtros."))
      }

      # Tarjetas en grid de 2 columnas
      tarjetas <- lapply(names(cat), function(id) {
        j <- cat[[id]]
        column(6,
          div(class = "card mb-3",
            div(class = "card-body",
              h5(class = "card-title", j$nombre),
              p(class = "card-text", j$descripcion),
              tags$div(
                tags$span(class = "badge bg-secondary me-1",
                          paste("Tipo:", j$tipo)),
                if (!is.null(j$tags)) {
                  lapply(j$tags, function(t) {
                    tags$span(class = "badge bg-info me-1", t)
                  })
                }
              ),
              br(),
              actionButton(
                session$ns(paste0("cargar_", id)),
                "Cargar juego",
                class = "btn-primary mt-2",
                onclick = sprintf(
                  "Shiny.setInputValue('%s', '%s', {priority: 'event'})",
                  session$ns("juego_a_cargar"), id
                )
              )
            )
          )
        )
      })

      tagList(
        h4(sprintf("Juegos disponibles (%d)", length(cat))),
        fluidRow(tarjetas)
      )
    })

    # --- Cargar juego seleccionado ----------------------------------------
    observeEvent(input$juego_a_cargar, {
      id <- input$juego_a_cargar
      cat <- catalogo()
      if (is.null(cat) || is.null(cat[[id]])) return()
      j <- cat[[id]]

      # Publicar evento al bus con el juego
      tryCatch({
        juego <- construir_juego_desde_catalogo(j)
        publicar("juego_seleccionado",
                 list(tipo = j$tipo, juego = juego, origen = "biblioteca"),
                 modulo_id = "biblioteca")
        showNotification(sprintf("Juego '%s' cargado.", j$nombre), type = "message")
      }, error = function(e) {
        showNotification(paste("Error al cargar:", e$message), type = "error")
      })
    })

    # --- Teoría ------------------------------------------------------------
    output$tex_juegos_clasicos <- renderUI({
      ruta <- file.path("modulos", "biblioteca", "teoria", "juegos_clasicos.tex")
      contenido <- leer_tex(ruta)
      renderizar_latex(contenido)
    })
  })
}