# =============================================================================
# Server del módulo 'estaticos'
# =============================================================================

server <- function(id) {
  moduleServer(id, function(input, output, session) {

    # --- Estado reactivo ---------------------------------------------------
    juego_actual <- reactiveVal(NULL)
    resultados   <- reactiveVal(NULL)

    # --- Plantillas de juegos clásicos -------------------------------------
    plantillas <- list(
      dilema_prisionero = list(
        jugadores = c("J1", "J2"),
        estrategias = list(J1 = c("C", "D"), J2 = c("C", "D")),
        pagos = list(
          matrix(c(3, 0, 5, 1), nrow = 2, byrow = TRUE),
          matrix(c(3, 5, 0, 1), nrow = 2, byrow = TRUE)
        )
      ),
      halcon_paloma = list(
        jugadores = c("J1", "J2"),
        estrategias = list(J1 = c("H", "P"), J2 = c("H", "P")),
        pagos = list(
          matrix(c(-2, 4, 0, 1), nrow = 2, byrow = TRUE),
          matrix(c(-2, 0, 4, 1), nrow = 2, byrow = TRUE)
        )
      ),
      batalla_sexos = list(
        jugadores = c("J1", "J2"),
        estrategias = list(J1 = c("O", "B"), J2 = c("O", "B")),
        pagos = list(
          matrix(c(2, 0, 0, 1), nrow = 2, byrow = TRUE),
          matrix(c(1, 0, 0, 2), nrow = 2, byrow = TRUE)
        )
      ),
      matching_pennies = list(
        jugadores = c("J1", "J2"),
        estrategias = list(J1 = c("H", "T"), J2 = c("H", "T")),
        pagos = list(
          matrix(c(1, -1, -1, 1), nrow = 2, byrow = TRUE),
          matrix(c(-1, 1, 1, -1), nrow = 2, byrow = TRUE)
        )
      ),
      coordinacion = list(
        jugadores = c("J1", "J2"),
        estrategias = list(J1 = c("A", "B"), J2 = c("A", "B")),
        pagos = list(
          matrix(c(2, 0, 0, 1), nrow = 2, byrow = TRUE),
          matrix(c(2, 0, 0, 1), nrow = 2, byrow = TRUE)
        )
      )
    )

    # --- Cargar plantilla --------------------------------------------------
    observeEvent(input$aplicar_plantilla, {
      nombre <- input$plantilla
      if (nombre == "personalizado") {
        n1 <- input$n_est_j1
        n2 <- input$n_est_j2
        A <- matrix(0, n1, n2)
        B <- matrix(0, n1, n2)
        juego <- nuevo_juego_estatico(
          jugadores = c("J1", "J2"),
          estrategias = list(
            J1 = paste0("E", seq_len(n1)),
            J2 = paste0("E", seq_len(n2))
          ),
          pagos = list(A, B)
        )
      } else {
        p <- plantillas[[nombre]]
        juego <- nuevo_juego_estatico(
          jugadores = p$jugadores,
          estrategias = p$estrategias,
          pagos = p$pagos
        )
      }

      juego_actual(juego)
      resultados(NULL)
      publicar("juego_seleccionado",
               list(tipo = "estatico", juego = juego, origen = "estaticos"),
               modulo_id = "estaticos")
    })

    # --- Matriz editable (rhandsontable) -----------------------------------
    output$matriz_editable <- renderUI({
      juego <- juego_actual()
      if (is.null(juego)) {
        return(div(class = "alert alert-info", "Selecciona una plantilla y pulsa 'Aplicar plantilla'."))
      }

      A <- juego$pagos[[1]]
      B <- juego$pagos[[2]]
      n <- nrow(A); m <- ncol(A)

      df <- data.frame(
        Estrategia = juego$estrategias[[juego$jugadores[1]]],
        stringsAsFactors = FALSE
      )
      for (j in seq_len(m)) {
        df[[paste0("J2_", juego$estrategias[[juego$jugadores[2]]][j])]] <-
          sprintf("(%g, %g)", A[, j], B[, j])
      }

      rhandsontable::rhandsontable(df, rowHeaders = NULL, stretchH = "all") %>%
        rhandsontable::hot_col("Estrategia", readOnly = TRUE)
    })

    # --- Matriz preview ----------------------------------------------------
    output$matriz_preview <- renderUI({
      juego <- juego_actual()
      if (is.null(juego)) {
        return(div(class = "alert alert-secondary", "Sin juego cargado."))
      }
      tabla_matriz_pagos(juego)
    })

    # --- Calcular equilibrios (VERSIÓN ROBUSTA CON tryCatch) ---------------
    observeEvent(input$calcular, {
      juego <- juego_actual()
      if (is.null(juego)) {
        showNotification("Primero carga un juego.", type = "warning")
        return()
      }

      # Intentar releer matriz editada (si el widget está montado)
      if (!is.null(input$matriz_editable)) {
        tryCatch({
          df <- rhandsontable::hot_to_r(input$matriz_editable)
          if (is.data.frame(df) && ncol(df) >= 2) {
            n <- nrow(df); m <- ncol(df) - 1
            A <- matrix(0, n, m); B <- matrix(0, n, m)
            for (i in seq_len(n)) {
              for (j in seq_len(m)) {
                val <- as.character(df[i, j + 1])
                nums <- as.numeric(regmatches(val, gregexpr("-?[0-9.]+", val))[[1]])
                if (length(nums) >= 2) {
                  A[i, j] <- nums[1]
                  B[i, j] <- nums[2]
                }
              }
            }
            juego$pagos <- list(A, B)
            juego_actual(juego)
          }
        }, error = function(e) {
          log_warn(sprintf("No se pudo leer la matriz editada: %s", e$message))
        })
      }

      # Calcular todo con protección por si falta un solver
      res <- tryCatch({
        list(
          nash_puro = resumen_nash_puro(juego),
          nash_mixto = tryCatch(nash_mixto(juego), error = function(e) list()),
          dominancia = tryCatch(eliminacion_iterativa_dominadas(juego, "estricta"),
                                error = function(e) NULL),
          racionalizabilidad = tryCatch(racionalizabilidad(juego),
                                        error = function(e) NULL),
          minimax = if (es_suma_cero(juego)) {
            tryCatch(minimax(juego), error = function(e) NULL)
          } else NULL,
          trembling_hand = tryCatch(trembling_hand(juego),
                                    error = function(e) NULL)
        )
      }, error = function(e) {
        showNotification(paste("Error al calcular:", e$message), type = "error")
        NULL
      })

      if (is.null(res)) return()

      resultados(res)

      # Publicar al bus
      eq_principal <- if (res$nash_puro$n_equilibrios > 0) {
        res$nash_puro$equilibrios[[1]]
      } else if (length(res$nash_mixto) > 0) {
        res$nash_mixto[[1]]
      } else NULL

      publicar("equilibrio_calculado",
               list(
                 juego_id = "estatico_actual",
                 tipo_equilibrio = if (res$nash_puro$n_equilibrios > 0) "nash_puro" else "nash_mixto",
                 equilibrio = eq_principal,
                 es_unico = res$nash_puro$es_unico
               ),
               modulo_id = "estaticos")

      showNotification("Equilibrios calculados.", type = "message")
    })

    # --- Resultados: Nash puro ---------------------------------------------
    output$res_nash_puro <- renderUI({
      res <- resultados()
      if (is.null(res)) return(div(class = "text-muted", "Pulsa 'Calcular equilibrios'."))

      np <- res$nash_puro
      if (np$n_equilibrios == 0) {
        return(div(class = "alert alert-warning", "No hay equilibrios de Nash puros."))
      }

      items <- lapply(np$equilibrios, function(eq) {
        tags$li(sprintf("Perfil (%s): pagos (%s)",
                        paste(eq$etiquetas, collapse = ", "),
                        paste(sprintf("%g", eq$pagos), collapse = ", ")))
      })

      tagList(
        div(class = "alert alert-success",
          strong(sprintf("%d equilibrio(s) puro(s):", np$n_equilibrios))
        ),
        tags$ul(items)
      )
    })

    # --- Resultados: Nash mixto --------------------------------------------
    output$res_nash_mixto <- renderUI({
      res <- resultados()
      if (is.null(res)) return(div(class = "text-muted", "Pulsa 'Calcular equilibrios'."))

      nm <- res$nash_mixto
      if (length(nm) == 0) {
        return(div(class = "alert alert-info", "No se encontraron equilibrios mixtos."))
      }

      items <- lapply(nm, function(eq) {
        tags$li(sprintf("J1: (%s) | J2: (%s)",
                        paste(sprintf("%.3f", eq$sigma_j1), collapse = ", "),
                        paste(sprintf("%.3f", eq$sigma_j2), collapse = ", ")))
      })

      tagList(
        strong(sprintf("%d equilibrio(s) mixto(s):", length(nm))),
        tags$ul(items)
      )
    })

    # --- Resultados: dominancia --------------------------------------------
    output$res_dominancia <- renderUI({
      res <- resultados()
      if (is.null(res)) return(div(class = "text-muted", "Pulsa 'Calcular equilibrios'."))

      dom <- res$dominancia
      if (is.null(dom)) return(div(class = "alert alert-warning", "No se pudo calcular dominancia."))
      if (dom$n_pasos == 0) {
        return(div(class = "alert alert-info", "No hay estrategias estrictamente dominadas."))
      }

      pasos <- lapply(dom$pasos, function(p) {
        tags$li(sprintf("Jugador %d: eliminadas %s; restantes %s",
                        p$jugador,
                        paste(p$eliminadas, collapse = ", "),
                        paste(p$restantes, collapse = ", ")))
      })

      tagList(
        strong(sprintf("%d paso(s) de eliminación:", dom$n_pasos)),
        tags$ol(pasos)
      )
    })

    # --- Resultados: minimax -----------------------------------------------
    output$res_minimax <- renderUI({
      res <- resultados()
      if (is.null(res)) return(div(class = "text-muted", "Pulsa 'Calcular equilibrios'."))

      mm <- res$minimax
      if (is.null(mm)) {
        return(div(class = "alert alert-info", "El juego no es de suma cero o el solver no está disponible."))
      }

      tagList(
        div(class = "alert alert-success",
          strong(sprintf("Valor minimax: %g", mm$valor))
        ),
        p(sprintf("Estrategia J1: (%s)", paste(sprintf("%.3f", mm$estrategia_j1), collapse = ", "))),
        p(sprintf("Estrategia J2: (%s)", paste(sprintf("%.3f", mm$estrategia_j2), collapse = ", ")))
      )
    })

    # --- Resultados: racionalizabilidad ------------------------------------
    output$res_racionalizabilidad <- renderUI({
      res <- resultados()
      if (is.null(res)) return(div(class = "text-muted", "Pulsa 'Calcular equilibrios'."))

      rac <- res$racionalizabilidad
      if (is.null(rac)) return(div(class = "alert alert-warning", "No se pudo calcular racionalizabilidad."))
      if (rac$n_pasos == 0) {
        return(div(class = "alert alert-info", "Todas las estrategias son racionalizables."))
      }

      items <- lapply(names(rac$estrategias_racionalizables), function(j) {
        tags$li(sprintf("%s: %s", j,
                        paste(rac$estrategias_racionalizables[[j]], collapse = ", ")))
      })

      tagList(
        strong("Estrategias racionalizables restantes:"),
        tags$ul(items)
      )
    })

    # --- Resultados: trembling hand ----------------------------------------
    output$res_trembling_hand <- renderUI({
      res <- resultados()
      if (is.null(res)) return(div(class = "text-muted", "Pulsa 'Calcular equilibrios'."))

      th <- res$trembling_hand
      if (is.null(th)) return(div(class = "alert alert-warning", "No se pudo calcular THPE."))
      if (th$n_thpe == 0) {
        return(div(class = "alert alert-warning", "No se encontraron THPE."))
      }

      items <- lapply(th$thpe, function(eq) {
        tags$li(sprintf("Perfil (%s)", paste(eq$etiquetas, collapse = ", ")))
      })

      tagList(
        strong(sprintf("%d THPE:", th$n_thpe)),
        tags$ul(items)
      )
    })

    # --- Visualizaciones ---------------------------------------------------
    output$plot_matriz <- plotly::renderPlotly({
      juego <- juego_actual()
      if (is.null(juego)) return(NULL)
      graficar_matriz_pagos(juego)
    })

    output$plot_simplex_2d <- plotly::renderPlotly({
      juego <- juego_actual()
      if (is.null(juego)) return(NULL)
      if (nrow(juego$pagos[[1]]) != 2 || ncol(juego$pagos[[1]]) != 2) {
        return(plotly::plot_ly() %>% plotly::layout(title = "Simplex 2D solo para juegos 2x2"))
      }
      graficar_simplex_2d(juego)
    })

    output$plot_mejor_respuesta <- plotly::renderPlotly({
      juego <- juego_actual()
      if (is.null(juego)) return(NULL)
      graficar_mejor_respuesta(juego)
    })

    # --- Teoría ------------------------------------------------------------
    render_tex_estatico <- function(archivo) {
      renderUI({
        ruta <- file.path("modulos", "estaticos", "teoria", archivo)
        contenido <- leer_tex(ruta)
        renderizar_latex(contenido)
      })
    }

    output$tex_nash       <- render_tex_estatico("nash.tex")
    output$tex_dominancia <- render_tex_estatico("dominancia.tex")
    output$tex_minimax    <- render_tex_estatico("minimax.tex")

        # --- Ejercicios --------------------------------------------------------
    output$ejercicios_estaticos_ui <- renderUI({
      tagList(
        h4("Ejercicios de juegos estáticos"),
        selectInput(
          session$ns("ejercicio_id"),
          "Selecciona un ejercicio",
          choices = listar_ejercicios_estaticos()
        ),
        uiOutput(session$ns("ejercicio_enunciado")),
        textInput(session$ns("respuesta_usuario"), "Tu respuesta:"),
        actionButton(session$ns("verificar_respuesta"), "Verificar", class = "btn-primary"),
        uiOutput(session$ns("feedback_ejercicio"))
      )
    })

    output$ejercicio_enunciado <- renderUI({
      req(input$ejercicio_id)
      ej <- obtener_ejercicio_estatico(input$ejercicio_id)
      if (is.null(ej)) return(NULL)
      renderizar_latex(ej$enunciado)
    })

    observeEvent(input$verificar_respuesta, {
      req(input$ejercicio_id, input$respuesta_usuario)
      ej <- obtener_ejercicio_estatico(input$ejercicio_id)
      if (is.null(ej)) return()

      juego <- ej$construir_juego()
      sol <- ej$solucion(juego)
      correcto <- ej$comparador(input$respuesta_usuario, sol)
      msg <- ej$feedback(correcto, input$respuesta_usuario, sol)

      output$feedback_ejercicio <- renderUI({
        div(class = if (correcto) "alert alert-success" else "alert alert-danger", msg)
      })
    })
  })
}