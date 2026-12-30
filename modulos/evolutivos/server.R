# =============================================================================
# Server del módulo 'evolutivos'
# =============================================================================

server <- function(id) {
  moduleServer(id, function(input, output, session) {

    # --- Estado reactivo ---------------------------------------------------
    juego_base_actual <- reactiveVal(NULL)
    juego_evolutivo_actual <- reactiveVal(NULL)
    resultado_replicador <- reactiveVal(NULL)
    resultado_moran <- reactiveVal(NULL)
    resultado_ess <- reactiveVal(NULL)
    freqs_iniciales <- reactiveVal(NULL)

    # --- Plantillas --------------------------------------------------------
    plantillas <- list(
      halcon_paloma = list(
        jugadores = c("J1", "J2"),
        estrategias = list(J1 = c("H", "P"), J2 = c("H", "P")),
        pagos = list(
          matrix(c(-2, 4, 0, 1), 2, byrow = TRUE),
          matrix(c(-2, 0, 4, 1), 2, byrow = TRUE)
        )
      ),
      coordinacion = list(
        jugadores = c("J1", "J2"),
        estrategias = list(J1 = c("A", "B"), J2 = c("A", "B")),
        pagos = list(
          matrix(c(2, 0, 0, 1), 2, byrow = TRUE),
          matrix(c(2, 0, 0, 1), 2, byrow = TRUE)
        )
      ),
      bienes_publicos = list(
        jugadores = c("J1", "J2"),
        estrategias = list(J1 = c("C", "N", "D"), J2 = c("C", "N", "D")),
        pagos = list(
          matrix(c(2, 1, 0, 1, 0.5, -1, 0, -1, -2), 3, byrow = TRUE),
          matrix(c(2, 1, 0, 1, 0.5, -1, 0, -1, -2), 3, byrow = TRUE)
        )
      ),
      rps = list(
        jugadores = c("J1", "J2"),
        estrategias = list(J1 = c("R", "P", "S"), J2 = c("R", "P", "S")),
        pagos = list(
          matrix(c(0, -1, 1, 1, 0, -1, -1, 1, 0), 3, byrow = TRUE),
          matrix(c(0, 1, -1, -1, 0, 1, 1, -1, 0), 3, byrow = TRUE)
        )
      )
    )

    # --- Aplicar plantilla -------------------------------------------------
    observeEvent(input$aplicar_plantilla, {
      nombre <- input$plantilla
      p <- plantillas[[nombre]]
      if (is.null(p)) return()
      juego <- nuevo_juego_estatico(
        jugadores = p$jugadores,
        estrategias = p$estrategias,
        pagos = p$pagos
      )
      juego_base_actual(juego)

      # Inicializar frecuencias uniformes
      n_est <- length(juego$estrategias$J1)
      fr <- rep(1/n_est, n_est)
      names(fr) <- juego$estrategias$J1
      freqs_iniciales(fr)

      publicar("juego_seleccionado",
               list(tipo = "evolutivo", juego = juego, origen = "evolutivos"),
               modulo_id = "evolutivos")
    })

    # --- UI de población inicial -------------------------------------------
    output$poblacion_inicial_ui <- renderUI({
      juego <- juego_base_actual()
      if (is.null(juego)) return(NULL)
      est <- juego$estrategias$J1
      fr <- freqs_iniciales()
      tagList(
        lapply(seq_along(est), function(i) {
          numericInput(
            session$ns(paste0("freq_", i)),
            paste0("Frecuencia ", est[i], ":"),
            value = fr[i], min = 0, max = 1, step = 0.05
          )
        })
      )
    })

    # --- Inicializar simulación --------------------------------------------
    observeEvent(input$inicializar, {
      juego <- juego_base_actual()
      if (is.null(juego)) {
        showNotification("Primero carga un juego.", type = "warning")
        return()
      }
      est <- juego$estrategias$J1
      fr <- sapply(seq_along(est), function(i) {
        val <- input[[paste0("freq_", i)]]
        if (is.null(val)) 1/length(est) else val
      })
      fr <- fr / sum(fr)  # normalizar
      names(fr) <- est
      freqs_iniciales(fr)

      je <- nuevo_juego_evolutivo_completo(
        juego,
        poblacion_inicial = as.list(fr),
        proceso = "replicador"
      )
      juego_evolutivo_actual(je)
      showNotification("Simulación inicializada.", type = "message")
    })

    # --- Matriz base -------------------------------------------------------
    output$matriz_base <- renderUI({
      juego <- juego_base_actual()
      if (is.null(juego)) {
        return(div(class = "alert alert-info", "Selecciona una plantilla y pulsa 'Aplicar plantilla'."))
      }
      tabla_matriz_pagos(juego)
    })

    # --- Simular replicador ------------------------------------------------
    observeEvent(input$simular_replicador, {
      juego <- juego_base_actual()
      if (is.null(juego)) {
        showNotification("Primero carga un juego.", type = "warning")
        return()
      }
      je <- juego_evolutivo_actual()
      if (is.null(je)) {
        est <- juego$estrategias$J1
        fr <- rep(1/length(est), length(est)); names(fr) <- est
        je <- nuevo_juego_evolutivo_completo(juego, as.list(fr), proceso = "replicador")
        juego_evolutivo_actual(je)
      }

      res <- tryCatch(
        dinamica_replicador(je, t_max = input$t_max, n_puntos = input$n_puntos),
        error = function(e) { showNotification(paste("Error:", e$message), type = "error"); NULL }
      )
      if (is.null(res)) return()
      resultado_replicador(res)

      output$plot_replicador_tiempo <- plotly::renderPlotly({
        A <- matriz_pagos_evolutiva(juego)
        tryCatch(graficar_replicador_2d(res, A), error = function(e) NULL)
      })
      output$plot_retrato_fase <- plotly::renderPlotly({
        A <- matriz_pagos_evolutiva(juego)
        tryCatch(graficar_retrato_fase_2d(A), error = function(e) NULL)
      })
      output$plot_simplex_3d <- plotly::renderPlotly({
        n_est <- length(juego$estrategias$J1)
        if (n_est == 3) {
          A <- matriz_pagos_evolutiva(juego)
          tryCatch(graficar_replicador_3d(res, A), error = function(e) NULL)
        } else {
          plotly::plot_ly() %>% plotly::layout(title = "Simplex 3D solo para 3 estrategias")
        }
      })
      output$res_replicador <- renderUI({
        tagList(
          p(sprintf("Estado final: %s",
                    paste(sprintf("%.3f", res$estado_final), collapse = ", "))),
          p(sprintf("Tiempo simulado: %g", input$t_max))
        )
      })
    })

    # --- Replicador con mutación -------------------------------------------
    observeEvent(input$simular_mutacion, {
      juego <- juego_base_actual()
      if (is.null(juego)) {
        showNotification("Primero carga un juego.", type = "warning")
        return()
      }
      est <- juego$estrategias$J1
      fr <- rep(1/length(est), length(est)); names(fr) <- est
      je <- nuevo_juego_evolutivo_completo(
        juego, as.list(fr), proceso = "replicador", mutacion = 0.05
      )
      res <- tryCatch(
        dinamica_replicador_mutacion(je, t_max = input$t_max, n_puntos = input$n_puntos),
        error = function(e) NULL
      )
      if (is.null(res)) return()
      output$plot_mutacion <- plotly::renderPlotly({
        df <- res$trayectoria
        n_est <- ncol(df) - 1
        nombres <- names(df)[-1]
        df_long <- data.frame(
          t = rep(df$t, n_est),
          Estrategia = rep(nombres, each = nrow(df)),
          Frecuencia = unlist(df[, -1])
        )
        plotly::plot_ly(df_long, x = ~t, y = ~Frecuencia, color = ~Estrategia,
                        type = "scatter", mode = "lines") %>%
          plotly::layout(title = "Replicador con mutación",
                         xaxis = list(title = "Tiempo"),
                         yaxis = list(title = "Frecuencia", range = c(0, 1)))
      })
    })

    # --- ESS ---------------------------------------------------------------
    observeEvent(input$calcular_ess, {
      juego <- juego_base_actual()
      if (is.null(juego)) {
        showNotification("Primero carga un juego.", type = "warning")
        return()
      }
      A <- matriz_pagos_evolutiva(juego)
      res <- tryCatch(encontrar_ess(A), error = function(e) NULL)
      if (is.null(res)) return()
      resultado_ess(res)

      output$res_ess <- renderUI({
        tagList(
          div(class = "alert alert-success",
            strong(sprintf("ESS encontradas: %d", res$n_ess))
          ),
          h6("ESS puras:"),
          tags$ul(lapply(res$ess_puras, function(e) {
            tags$li(sprintf("Estrategia %d", e$estrategia))
          })),
          h6("ESS mixtas:"),
          tags$ul(lapply(res$ess_mixtas, function(e) {
            tags$li(sprintf("Mixta: (%s)",
                            paste(sprintf("%.3f", e$x), collapse = ", ")))
          }))
        )
      })
    })

    output$plot_cuencas <- plotly::renderPlotly({
      juego <- juego_base_actual()
      if (is.null(juego)) return(NULL)
      A <- matriz_pagos_evolutiva(juego)
      n_est <- nrow(A)
      if (n_est == 2) {
        tryCatch(graficar_cuencas_2d(A, n_puntos = 30, n_pasos = 500),
                 error = function(e) NULL)
      } else {
        tryCatch(graficar_cuencas_3d(A, n_puntos = 10),
                 error = function(e) NULL)
      }
    })

    # --- Moran -------------------------------------------------------------
    observeEvent(input$simular_moran, {
      juego <- juego_base_actual()
      if (is.null(juego)) {
        showNotification("Primero carga un juego.", type = "warning")
        return()
      }
      A <- matriz_pagos_evolutiva(juego)
      N <- input$N_moran
      i_ini <- min(input$i_inicial, N - 1)
      res <- tryCatch(
        simular_moran(A, N = N, i_inicial = i_ini, pasos = input$pasos_moran),
        error = function(e) NULL
      )
      if (is.null(res)) return()
      resultado_moran(res)

      output$plot_moran <- plotly::renderPlotly({
        graficar_moran(res, N = N)
      })
      output$res_moran <- renderUI({
        tagList(
          p(sprintf("Estado final: %d individuos de tipo 1", res$estado_final)),
          p(sprintf("¿Fijado? %s", if (res$fijado) "Sí" else "No")),
          p(sprintf("¿Extinto? %s", if (res$extinto) "Sí" else "No"))
        )
      })
    })

    observeEvent(input$calcular_fijacion, {
      juego <- juego_base_actual()
      if (is.null(juego)) {
        showNotification("Primero carga un juego.", type = "warning")
        return()
      }
      A <- matriz_pagos_evolutiva(juego)
      N_vals <- c(10, 20, 50, 100)
      res <- tryCatch(
        graficar_prob_fijacion(A, i_inicial = 1, N_vals = N_vals,
                                n_simulaciones = input$n_sim_fijacion),
        error = function(e) NULL
      )
      if (is.null(res)) return()
      output$plot_fijacion <- plotly::renderPlotly({ res })
    })

    # --- Teoría ------------------------------------------------------------
    render_tex_evo <- function(archivo) {
      renderUI({
        ruta <- file.path("modulos", "evolutivos", "teoria", archivo)
        contenido <- leer_tex(ruta)
        renderizar_latex(contenido)
      })
    }
    output$tex_replicador <- render_tex_evo("replicador.tex")
    output$tex_ess       <- render_tex_evo("ess.tex")
    output$tex_moran     <- render_tex_evo("moran.tex")

    # --- Ejercicios --------------------------------------------------------
    output$ejercicios_evolutivos_ui <- renderUI({
      tagList(
        h4("Ejercicios de juegos evolutivos"),
        selectInput(
          session$ns("ejercicio_evo_id"),
          "Selecciona un ejercicio",
          choices = listar_ejercicios_evolutivos()
        ),
        uiOutput(session$ns("ejercicio_evo_enunciado")),
        textInput(session$ns("respuesta_evo_usuario"), "Tu respuesta:"),
        actionButton(session$ns("verificar_evo_respuesta"), "Verificar", class = "btn-primary"),
        uiOutput(session$ns("feedback_evo_ejercicio"))
      )
    })

    output$ejercicio_evo_enunciado <- renderUI({
      req(input$ejercicio_evo_id)
      ej <- obtener_ejercicio_evolutivo(input$ejercicio_evo_id)
      if (is.null(ej)) return(NULL)
      renderizar_latex(ej$enunciado)
    })

    observeEvent(input$verificar_evo_respuesta, {
      req(input$ejercicio_evo_id, input$respuesta_evo_usuario)
      ej <- obtener_ejercicio_evolutivo(input$ejercicio_evo_id)
      if (is.null(ej)) return()
      juego <- if (is.function(ej$construir_juego)) ej$construir_juego() else ej$juego
      sol <- ej$solucion(juego)
      correcto <- ej$comparador(input$respuesta_evo_usuario, sol)
      msg <- ej$feedback(correcto, input$respuesta_evo_usuario, sol)
      output$feedback_evo_ejercicio <- renderUI({
        div(class = if (correcto) "alert alert-success" else "alert alert-danger", msg)
      })
    })
  })
}