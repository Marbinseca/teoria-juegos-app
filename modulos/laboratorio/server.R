# =============================================================================
# Server del módulo 'laboratorio'
# =============================================================================

server <- function(id) {
  moduleServer(id, function(input, output, session) {

    # --- Estado reactivo ---------------------------------------------------
    juego_actual <- reactiveVal(NULL)
    escenarios <- reactiveVal(list())
    resultado_comparacion <- reactiveVal(NULL)

    # --- Suscribirse al bus ------------------------------------------------
    suscribir("juego_seleccionado", function(payload) {
      if (!is.null(payload$juego)) {
        juego_actual(payload$juego)
      }
    }, id_suscriptor = paste0("laboratorio_", id))

    # --- Info del juego actual ---------------------------------------------
    output$juego_actual_info <- renderUI({
      j <- juego_actual()
      if (is.null(j)) {
        return(div(class = "alert alert-info",
          "No hay juego cargado. Carga uno desde Biblioteca o aplica una plantilla en Estáticos; después vuelve al Laboratorio."))
      }
      tipo <- if (!is.null(j$tipo)) j$tipo else "desconocido"
      n_jug <- if (!is.null(j$jugadores)) length(j$jugadores) else NA
      tagList(
        p(sprintf("Tipo: %s", tipo)),
        p(sprintf("Jugadores: %s", if (is.na(n_jug)) "?" else n_jug)),
        if (!is.null(j$metadatos$nombre)) p(sprintf("Nombre: %s", j$metadatos$nombre))
      )
    })

    # --- Sensibilidad: pago ------------------------------------------------
    observeEvent(input$calcular_sensibilidad_pago, {
      j <- juego_actual()
      if (is.null(j)) {
        showNotification(
          "No hay juego cargado. Carga uno desde Biblioteca o aplica una plantilla en Estáticos.",
          type = "warning"
        )
        return()
      }
      if (!inherits(j, "JuegoEstatico")) {
        showNotification("El análisis de pago requiere un juego estático.", type = "warning")
        return()
      }

      parametros_pago <- c(input$pago_min, input$pago_max, input$pago_paso)
      if (length(parametros_pago) != 3 || any(!is.finite(parametros_pago)) ||
          input$pago_paso <= 0 || input$pago_max <= input$pago_min) {
        showNotification("Revisa el rango y el paso del análisis de pago.", type = "error")
        return()
      }
      n_valores <- floor((input$pago_max - input$pago_min) / input$pago_paso) + 1
      if (n_valores > 41) {
        showNotification(
          "El análisis admite hasta 41 valores. Aumenta el paso o reduce el rango.",
          type = "warning"
        )
        return()
      }

      valores <- seq(input$pago_min, input$pago_max, by = input$pago_paso)
      res <- tryCatch(
        sensibilidad_pago(
          j, input$pago_jugador, input$pago_fila, input$pago_col, valores,
          max_intentos_mixtos = 20
        ),
        error = function(e) { showNotification(e$message, type = "error"); NULL }
      )
      if (is.null(res)) return()

      output$res_sensibilidad <- renderUI({
        tagList(
          p(sprintf("Valores analizados: %d", nrow(res))),
          p(sprintf("Rango de Nash puros: %d a %d",
                    min(res$n_nash_puro, na.rm = TRUE),
                    max(res$n_nash_puro, na.rm = TRUE)))
        )
      })

      output$plot_sensibilidad <- plotly::renderPlotly({
        plotly::plot_ly(res, x = ~valor) %>%
          plotly::add_trace(y = ~n_nash_puro, type = "scatter", mode = "lines+markers",
                            name = "Nash puros") %>%
          plotly::add_trace(y = ~n_nash_mixto, type = "scatter", mode = "lines+markers",
                            name = "Nash mixtos") %>%
          plotly::layout(
            title = "Sensibilidad del número de equilibrios al pago",
            xaxis = list(title = "Valor del pago"),
            yaxis = list(title = "Número de equilibrios")
          )
      })
    })

    # --- Sensibilidad: delta ----------------------------------------------
    observeEvent(input$calcular_sensibilidad_delta, {
      j <- juego_actual()
      if (is.null(j)) {
        showNotification(
          "No hay juego cargado. Carga uno desde Biblioteca o aplica una plantilla en Estáticos.",
          type = "warning"
        )
        return()
      }
      if (!inherits(j, "JuegoEstatico")) {
        showNotification("El análisis de delta requiere un juego estático.", type = "warning")
        return()
      }

      # Perfil de cooperación por defecto (1,1) y castigo (último, último)
      n <- nrow(j$pagos[[1]]); m <- ncol(j$pagos[[1]])
      pc <- c(1, 1); pca <- c(n, m)

      res <- tryCatch(
        sensibilidad_delta(j, pc, pca),
        error = function(e) { showNotification(e$message, type = "error"); NULL }
      )
      if (is.null(res)) return()

      output$res_sensibilidad <- renderUI({
        tagList(
          p(sprintf("δ crítico: %.4f", res$delta_critico[1])),
          p(sprintf("Sostenible para δ >= %.4f", res$delta_critico[1]))
        )
      })

      output$plot_sensibilidad <- plotly::renderPlotly({
        plotly::plot_ly(res, x = ~delta, y = ~sostenible,
                        type = "scatter", mode = "markers",
                        marker = list(size = 10, color = ~sostenible,
                                      colorscale = "Viridis")) %>%
          plotly::layout(
            title = "Sostenibilidad de la cooperación vs delta",
            xaxis = list(title = "delta"),
            yaxis = list(title = "Sostenible")
          )
      })
    })

    # --- Sensibilidad: mutación --------------------------------------------
    observeEvent(input$calcular_sensibilidad_mutacion, {
      j <- juego_actual()
      if (is.null(j)) {
        showNotification(
          "No hay juego cargado. Carga uno desde Biblioteca o aplica una plantilla en Estáticos.",
          type = "warning"
        )
        return()
      }
      if (!inherits(j, "JuegoEstatico")) {
        showNotification("El análisis de mutación requiere un juego estático.", type = "warning")
        return()
      }

      est <- j$estrategias$J1
      fr <- rep(1/length(est), length(est)); names(fr) <- est
      res <- tryCatch(
        sensibilidad_mutacion(j, as.list(fr)),
        error = function(e) { showNotification(e$message, type = "error"); NULL }
      )
      if (is.null(res) || nrow(res) == 0) return()

      output$res_sensibilidad <- renderUI({
        tagList(
          p(sprintf("Mutaciones analizadas: %d",
                    length(unique(res$mutacion)))),
          p(sprintf("Estrategias: %d", length(unique(res$estrategia))))
        )
      })

      output$plot_sensibilidad <- plotly::renderPlotly({
        plotly::plot_ly(res, x = ~mutacion, y = ~frecuencia_final,
                        color = ~factor(estrategia),
                        type = "scatter", mode = "lines+markers") %>%
          plotly::layout(
            title = "Frecuencia final vs tasa de mutación",
            xaxis = list(title = "Tasa de mutación"),
            yaxis = list(title = "Frecuencia final")
          )
      })
    })

    # --- Generar escenarios ------------------------------------------------
    observeEvent(input$generar_escenarios, {
      tipo <- input$tipo_escenario
      grid <- switch(tipo,
        "delta" = list(delta = c(0.5, 0.7, 0.9)),
        "mutacion" = list(mutacion = c(0, 0.01, 0.05, 0.1)),
        "pago" = list(pago = c(-2, 0, 2, 4)),
        list()
      )
      esc <- generar_escenarios_grid(paste0("Esc_", tipo), grid)
      escenarios(esc)
      showNotification(sprintf("%d escenarios generados.", length(esc)), type = "message")
    })

    # --- Comparar escenarios -----------------------------------------------
    observeEvent(input$comparar, {
      j <- juego_actual()
      if (is.null(j)) {
        showNotification(
          "No hay juego cargado. Carga uno desde Biblioteca o aplica una plantilla en Estáticos.",
          type = "warning"
        )
        return()
      }
      esc <- escenarios()
      if (length(esc) == 0) {
        showNotification("Primero genera escenarios.", type = "warning")
        return()
      }

      # Si es juego estático, comparar directamente
      if (inherits(j, "JuegoEstatico")) {
        df <- tryCatch(comparar_escenarios(j, esc), error = function(e) NULL)
        if (is.null(df)) return()
        resultado_comparacion(df)

        output$res_comparacion <- renderUI({
          tagList(
            p(sprintf("Escenarios comparados: %d", nrow(df))),
            p("Ver tabla y gráfico abajo.")
          )
        })

        output$tabla_comparacion <- renderTable({
          df
        }, striped = TRUE, bordered = TRUE, hover = TRUE)

        output$plot_comparacion <- plotly::renderPlotly({
          df_long <- data.frame(
            Escenario = rep(df$Escenario, 2),
            Metrica = rep(c("Nash puros", "Nash mixtos"), each = nrow(df)),
            Valor = c(df$Nash_puros, df$Nash_mixtos)
          )
          plotly::plot_ly(df_long, x = ~Escenario, y = ~Valor, color = ~Metrica,
                          type = "bar") %>%
            plotly::layout(
              title = "Comparación de escenarios",
              xaxis = list(title = "Escenario"),
              yaxis = list(title = "Valor")
            )
        })
      } else {
        showNotification("Comparación de escenarios solo para juegos estáticos por ahora.",
                         type = "warning")
      }
    })

    # --- Teoría ------------------------------------------------------------
    output$tex_sensibilidad <- renderUI({
      ruta <- file.path("modulos", "laboratorio", "teoria", "sensibilidad.tex")
      contenido <- leer_tex(ruta)
      renderizar_latex(contenido)
    })
  })
}