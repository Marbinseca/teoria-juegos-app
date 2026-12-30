# =============================================================================
# Server del módulo 'repetidos'
# =============================================================================

server <- function(id) {
  moduleServer(id, function(input, output, session) {

    # --- Estado reactivo ---------------------------------------------------
    juego_base_actual <- reactiveVal(NULL)
    juego_repetido_actual <- reactiveVal(NULL)
    resultado_folk <- reactiveVal(NULL)
    resultado_delta <- reactiveVal(NULL)
    resultado_simulacion <- reactiveVal(NULL)

    # --- Plantillas de juego base ------------------------------------------
    plantillas_base <- list(
      dilema_prisionero = list(
        jugadores = c("J1", "J2"),
        estrategias = list(J1 = c("C", "D"), J2 = c("C", "D")),
        pagos = list(
          matrix(c(3, 0, 5, 1), 2, byrow = TRUE),
          matrix(c(3, 5, 0, 1), 2, byrow = TRUE)
        )
      ),
      halcon_paloma = list(
        jugadores = c("J1", "J2"),
        estrategias = list(J1 = c("H", "P"), J2 = c("H", "P")),
        pagos = list(
          matrix(c(-2, 4, 0, 1), 2, byrow = TRUE),
          matrix(c(-2, 0, 4, 1), 2, byrow = TRUE)
        )
      ),
      batalla_sexos = list(
        jugadores = c("J1", "J2"),
        estrategias = list(J1 = c("O", "B"), J2 = c("O", "B")),
        pagos = list(
          matrix(c(2, 0, 0, 1), 2, byrow = TRUE),
          matrix(c(1, 0, 0, 2), 2, byrow = TRUE)
        )
      ),
      coordinacion = list(
        jugadores = c("J1", "J2"),
        estrategias = list(J1 = c("A", "B"), J2 = c("A", "B")),
        pagos = list(
          matrix(c(2, 0, 0, 1), 2, byrow = TRUE),
          matrix(c(2, 0, 0, 1), 2, byrow = TRUE)
        )
      )
    )

    # --- Aplicar plantilla de juego base -----------------------------------
    observeEvent(input$aplicar_base, {
      nombre <- input$plantilla_base
      p <- plantillas_base[[nombre]]
      if (is.null(p)) {
        showNotification("Plantilla no encontrada.", type = "error")
        return()
      }
      juego <- nuevo_juego_estatico(
        jugadores = p$jugadores,
        estrategias = p$estrategias,
        pagos = p$pagos
      )
      juego_base_actual(juego)

      # Actualizar selectores de perfiles
      est_j1 <- juego$estrategias$J1
      est_j2 <- juego$estrategias$J2
      updateSelectInput(session, "perfil_coop_j1", choices = est_j1, selected = est_j1[1])
      updateSelectInput(session, "perfil_coop_j2", choices = est_j2, selected = est_j2[1])
      updateSelectInput(session, "perfil_cast_j1", choices = est_j1, selected = est_j1[length(est_j1)])
      updateSelectInput(session, "perfil_cast_j2", choices = est_j2, selected = est_j2[length(est_j2)])

      # Crear juego repetido inicial
      if (input$horizonte == "infinito") {
        jr <- nuevo_juego_repetido_completo(
          juego, horizonte = "infinito", delta = input$delta
        )
      } else {
        jr <- nuevo_juego_repetido_completo(
          juego, horizonte = "finito", delta = input$delta, T = input$T
        )
      }
      juego_repetido_actual(jr)

      publicar("juego_seleccionado",
               list(tipo = "repetido", juego = jr, origen = "repetidos"),
               modulo_id = "repetidos")
    })

    # --- Actualizar δ / horizonte ------------------------------------------
    observe({
      jb <- juego_base_actual()
      if (is.null(jb)) return()
      if (input$horizonte == "infinito") {
        jr <- nuevo_juego_repetido_completo(
          jb, horizonte = "infinito", delta = input$delta
        )
      } else {
        jr <- nuevo_juego_repetido_completo(
          jb, horizonte = "finito", delta = input$delta, T = input$T
        )
      }
      juego_repetido_actual(jr)
    })

    # --- Matriz base -------------------------------------------------------
    output$matriz_base <- renderUI({
      juego <- juego_base_actual()
      if (is.null(juego)) {
        return(div(class = "alert alert-info", "Selecciona una plantilla y pulsa 'Aplicar plantilla'."))
      }
      tabla_matriz_pagos(juego)
    })

    # --- Folk Theorem ------------------------------------------------------
    observeEvent(input$calcular_folk, {
      jb <- juego_base_actual()
      if (is.null(jb)) {
        showNotification("Primero carga un juego base.", type = "warning")
        return()
      }
      res <- tryCatch(folk_theorem(jb, delta = input$delta), error = function(e) {
        showNotification(paste("Error:", e$message), type = "error")
        NULL
      })
      if (is.null(res)) return()
      resultado_folk(res)

      publicar("equilibrio_calculado",
               list(juego_id = "repetido_actual", tipo_equilibrio = "folk",
                    equilibrio = res, es_unico = FALSE),
               modulo_id = "repetidos")
    })

    output$res_folk <- renderUI({
      res <- resultado_folk()
      if (is.null(res)) return(div(class = "text-muted", "Pulsa 'Calcular Folk Theorem'."))
      tagList(
        div(class = "alert alert-success",
          strong(sprintf("Vértices sostenibles: %d", res$n_vertices_sostenibles))
        ),
        p(sprintf("Minmax: J1 = %.3f, J2 = %.3f", res$minmax[1], res$minmax[2])),
        p(sprintf("δ = %.3f", res$delta))
      )
    })

    output$plot_region <- plotly::renderPlotly({
      jb <- juego_base_actual()
      if (is.null(jb)) return(NULL)
      tryCatch(graficar_region_cooperacion(jb, delta = input$delta),
               error = function(e) NULL)
    })

    output$res_minmax <- renderUI({
      jb <- juego_base_actual()
      if (is.null(jb)) return(NULL)
      mm <- tryCatch(pago_minmax(jb), error = function(e) c(NA, NA))
      nash <- tryCatch(pago_nash_etapa(jb), error = function(e) c(NA, NA))
      tagList(
        p(sprintf("Minmax: J1 = %.3f, J2 = %.3f", mm[1], mm[2])),
        p(sprintf("Nash de la etapa: J1 = %.3f, J2 = %.3f", nash[1], nash[2]))
      )
    })

    # --- δ crítico ---------------------------------------------------------
    observeEvent(input$calcular_delta, {
      jb <- juego_base_actual()
      if (is.null(jb)) {
        showNotification("Primero carga un juego base.", type = "warning")
        return()
      }
      # Convertir etiquetas a índices
      est_j1 <- jb$estrategias$J1
      est_j2 <- jb$estrategias$J2
      pc <- c(which(est_j1 == input$perfil_coop_j1), which(est_j2 == input$perfil_coop_j2))
      pca <- c(which(est_j1 == input$perfil_cast_j1), which(est_j2 == input$perfil_cast_j2))

      res_grim <- tryCatch(delta_critico_grim(jb, pc, pca), error = function(e) NULL)
      res_opt <- tryCatch(delta_critico_optimo(jb, pc), error = function(e) NULL)
      resultado_delta(list(grim = res_grim, opt = res_opt, pc = pc, pca = pca))

      output$res_delta_grim <- renderUI({
        if (is.null(res_grim)) return(div(class = "alert alert-danger", "Error."))
        tagList(
          div(class = "alert alert-info",
            strong(sprintf("δ crítico = %.4f", res_grim$delta_critico)),
            p(sprintf("Sostenible si: %s", res_grim$sostenible_si))
          ),
          p(sprintf("δ por jugador: J1 = %.4f, J2 = %.4f",
                    res_grim$deltas_por_jugador[1], res_grim$deltas_por_jugador[2])),
          p(sprintf("Cooperación: (%s)", paste(res_grim$u_coop, collapse = ", "))),
          p(sprintf("Castigo: (%s)", paste(res_grim$u_castigo, collapse = ", ")))
        )
      })

      output$res_delta_optimo <- renderUI({
        if (is.null(res_opt)) return(div(class = "alert alert-danger", "Error."))
        tagList(
          div(class = "alert alert-success",
            strong(sprintf("δ crítico óptimo = %.4f", res_opt$delta_critico_optimo))
          ),
          p(sprintf("Castigo óptimo: (%d, %d)",
                    res_opt$castigo_optimo[1], res_opt$castigo_optimo[2]))
        )
      })
    })

    output$plot_delta_critico <- plotly::renderPlotly({
      jb <- juego_base_actual()
      if (is.null(jb)) return(NULL)
      tryCatch(graficar_delta_critico(jb), error = function(e) NULL)
    })

    output$plot_heatmap <- plotly::renderPlotly({
      jb <- juego_base_actual()
      if (is.null(jb)) return(NULL)
      pc <- c(1, 1)  # perfil por defecto: (C, C)
      tryCatch(heatmap_estabilidad(jb, pc), error = function(e) NULL)
    })

    # --- Simulación --------------------------------------------------------
    observeEvent(input$simular, {
      jb <- juego_base_actual()
      if (is.null(jb)) {
        showNotification("Primero carga un juego base.", type = "warning")
        return()
      }
      T_sim <- input$T_sim
      delta <- input$delta

      # Estrategias
      est_j1 <- input$est_j1
      est_j2 <- input$est_j2

      # Definir funciones de estrategia
      estrategia_j1_fn <- function(historial) {
        switch(est_j1,
          "grim" = {
            if (length(historial) == 0) return(1)  # cooperar
            # Si J2 desertó alguna vez, desertar
            if (any(vapply(historial, function(h) h$j2 != 1, logical(1)))) return(2)
            return(1)
          },
          "tft" = {
            if (length(historial) == 0) return(1)
            return(historial[[length(historial)]]$j2)
          },
          "siempre_coop" = return(1),
          "siempre_def" = return(2)
        )
      }

      estrategia_j2_fn <- function(historial) {
        switch(est_j2,
          "grim" = {
            if (length(historial) == 0) return(1)
            if (any(vapply(historial, function(h) h$j1 != 1, logical(1)))) return(2)
            return(1)
          },
          "tft" = {
            if (length(historial) == 0) return(1)
            return(historial[[length(historial)]]$j1)
          },
          "siempre_coop" = return(1),
          "siempre_def" = return(2)
        )
      }

      res <- tryCatch(
        simular_repetido_finito(
          nuevo_juego_repetido_completo(jb, horizonte = "finito", delta = delta, T = T_sim),
          estrategia_j1_fn, estrategia_j2_fn
        ),
        error = function(e) NULL
      )
      if (is.null(res)) return()
      resultado_simulacion(res)

      output$plot_trayectoria <- plotly::renderPlotly({
        graficar_trayectoria_pagos(res$pagos_trayectoria, delta = delta)
      })

      output$plot_acciones <- plotly::renderPlotly({
        graficar_trayectoria_acciones(
          res$historial,
          jb$estrategias$J1,
          jb$estrategias$J2
        )
      })

      output$res_simulacion <- renderUI({
        tagList(
          p(sprintf("Pagos totales descontados: J1 = %.3f, J2 = %.3f",
                    res$pagos_totales[1], res$pagos_totales[2])),
          p(sprintf("Períodos simulados: %d", T_sim)),
          p(sprintf("Estrategias: J1 = %s, J2 = %s", est_j1, est_j2))
        )
      })
    })

    # --- Teoría ------------------------------------------------------------
    render_tex_repetido <- function(archivo) {
      renderUI({
        ruta <- file.path("modulos", "repetidos", "teoria", archivo)
        contenido <- leer_tex(ruta)
        renderizar_latex(contenido)
      })
    }

    output$tex_folk      <- render_tex_repetido("folk_theorem.tex")
    output$tex_friedman  <- render_tex_repetido("friedman.tex")
    output$tex_abreu     <- render_tex_repetido("abreu.tex")

    # --- Ejercicios --------------------------------------------------------
    output$ejercicios_repetidos_ui <- renderUI({
      tagList(
        h4("Ejercicios de juegos repetidos"),
        selectInput(
          session$ns("ejercicio_rep_id"),
          "Selecciona un ejercicio",
          choices = listar_ejercicios_repetidos()
        ),
        uiOutput(session$ns("ejercicio_rep_enunciado")),
        textInput(session$ns("respuesta_rep_usuario"), "Tu respuesta:"),
        actionButton(session$ns("verificar_rep_respuesta"), "Verificar", class = "btn-primary"),
        uiOutput(session$ns("feedback_rep_ejercicio"))
      )
    })

    output$ejercicio_rep_enunciado <- renderUI({
      req(input$ejercicio_rep_id)
      ej <- obtener_ejercicio_repetido(input$ejercicio_rep_id)
      if (is.null(ej)) return(NULL)
      renderizar_latex(ej$enunciado)
    })

    observeEvent(input$verificar_rep_respuesta, {
      req(input$ejercicio_rep_id, input$respuesta_rep_usuario)
      ej <- obtener_ejercicio_repetido(input$ejercicio_rep_id)
      if (is.null(ej)) return()

      juego <- if (is.function(ej$construir_juego)) ej$construir_juego() else ej$juego
      sol <- ej$solucion(juego)
      correcto <- ej$comparador(input$respuesta_rep_usuario, sol)
      msg <- ej$feedback(correcto, input$respuesta_rep_usuario, sol)

      output$feedback_rep_ejercicio <- renderUI({
        div(class = if (correcto) "alert alert-success" else "alert alert-danger", msg)
      })
    })
  })
}