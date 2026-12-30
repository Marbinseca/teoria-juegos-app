# =============================================================================
# Server del módulo 'ejercicios'
# =============================================================================

server <- function(id) {
  moduleServer(id, function(input, output, session) {

    # --- Inicializar registro ---------------------------------------------
    if (!.estado_ejercicios$inicializado ||
        length(.estado_ejercicios$ejercicios) == 0L) {
      inicializar_registro_ejercicios()
      descubrir_ejercicios_modulos()
    }
    ejercicios_disponibles <- reactiveVal(listar_todos_ejercicios())

    # --- Catálogo filtrado ------------------------------------------------
    catalogo_filtrado <- reactive({
      todos <- ejercicios_disponibles()
      mod <- input$filtro_modulo
      tip <- input$filtro_tipo
      if (!is.null(mod) && mod != "todos") {
        todos <- Filter(function(e) identical(e$modulo_origen, mod), todos)
      }
      if (!is.null(tip) && tip != "todos") {
        todos <- Filter(function(e) identical(e$tipo, tip), todos)
      }
      todos
    })

    # --- Actualizar filtros ------------------------------------------------
    observe({
      todos <- ejercicios_disponibles()
      mods <- unique(vapply(todos, function(e) e$modulo_origen, character(1)))
      tips <- unique(vapply(todos, function(e) e$tipo, character(1)))
      updateSelectInput(session, "filtro_modulo",
                        choices = c("Todos" = "todos", setNames(mods, mods)),
                        selected = input$filtro_modulo %||% "todos")
      updateSelectInput(session, "filtro_tipo",
                        choices = c("Todos" = "todos", setNames(tips, tips)),
                        selected = input$filtro_tipo %||% "todos")

      # Actualizar selector de ejercicio
      ids <- names(todos) %||% character()
      titulos <- vapply(todos, function(e) e$titulo, character(1))
      seleccionado <- input$ejercicio_sel
      if (is.null(seleccionado) && length(ids) > 0) {
        seleccionado <- ids[[1]]
      }
      updateSelectInput(session, "ejercicio_sel",
                        choices = setNames(ids, titulos),
                        selected = seleccionado)
    })

    # --- Catálogo UI -------------------------------------------------------
    output$catalogo_ui <- renderUI({
      cat <- catalogo_filtrado()
      if (length(cat) == 0) {
        return(div(class = "alert alert-info", "No hay ejercicios disponibles."))
      }

      tarjetas <- lapply(names(cat), function(id) {
        e <- cat[[id]]
        column(4,
          div(class = "card mb-3",
            div(class = "card-body",
              h6(class = "card-title", e$titulo),
              p(class = "card-text small",
                sprintf("Módulo: %s", e$modulo_origen)),
              tags$span(class = "badge bg-secondary me-1", e$tipo),
              br(),
              actionButton(
                session$ns(paste0("sel_", id)),
                "Resolver",
                class = "btn-primary btn-sm mt-2",
                onclick = sprintf(
                  "Shiny.setInputValue('%s', '%s', {priority: 'event'})",
                  session$ns("seleccionar_ejercicio"), id
                )
              )
            )
          )
        )
      })

      tagList(
        h5(sprintf("Ejercicios disponibles (%d)", length(cat))),
        fluidRow(tarjetas)
      )
    })

    # --- Seleccionar ejercicio --------------------------------------------
    observeEvent(input$seleccionar_ejercicio, {
      id <- input$seleccionar_ejercicio
      updateSelectInput(session, "ejercicio_sel", selected = id)
      # Cambiar a pestaña Resolver
      bslib::nav_select("tabs_ejercicios", selected = "Resolver", session = session)
    })

    # --- Enunciado ---------------------------------------------------------
    output$ejercicio_enunciado <- renderUI({
      req(input$ejercicio_sel)
      e <- obtener_ejercicio(input$ejercicio_sel)
      if (is.null(e)) return(NULL)
      renderizar_latex(e$enunciado)
    })

    # --- Verificar ---------------------------------------------------------
    observeEvent(input$verificar, {
      req(input$ejercicio_sel, input$respuesta)
      e <- obtener_ejercicio(input$ejercicio_sel)
      if (is.null(e)) return()

      res <- verificar_y_publicar(e, input$respuesta)
      registrar_intento(e$id, res$correcto)

      output$feedback_ui <- renderUI({
        div(class = if (res$correcto) "alert alert-success" else "alert alert-danger",
            res$feedback)
      })
    })

    # --- Mostrar solución --------------------------------------------------
    observeEvent(input$mostrar_solucion, {
      req(input$ejercicio_sel)
      e <- obtener_ejercicio(input$ejercicio_sel)
      if (is.null(e)) return()
      juego <- if (is.function(e$construir_juego)) e$construir_juego() else e$juego
      sol <- tryCatch(calcular_solucion_ejercicio(e, juego), error = function(err) {
        log_error(sprintf("Error calculando solución de '%s': %s", e$id, err$message))
        "No disponible"
      })
      output$feedback_ui <- renderUI({
        div(class = "alert alert-info",
            strong("Solución:"),
            p(paste(sol, collapse = "; ")))
      })
    })

    # --- Progreso ----------------------------------------------------------
    output$tabla_progreso <- renderTable({
      obtener_progreso()
    }, striped = TRUE, bordered = TRUE)

    observeEvent(input$reiniciar_progreso, {
      reiniciar_progreso()
      showNotification("Progreso reiniciado.", type = "message")
    })

    # --- Teoría ------------------------------------------------------------
    output$tex_como_resolver <- renderUI({
      ruta <- file.path("modulos", "ejercicios", "teoria", "como_resolver.tex")
      contenido <- leer_tex(ruta)
      renderizar_latex(contenido)
    })
  })
}