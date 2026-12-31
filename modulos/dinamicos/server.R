# =============================================================================
# Server del módulo 'dinamicos'
# =============================================================================

server <- function(id) {
  moduleServer(id, function(input, output, session) {

    # --- Estado reactivo ---------------------------------------------------
    juego_actual <- reactiveVal(NULL)
    resultado_spe <- reactiveVal(NULL)
    juego_senalizacion_actual <- reactiveVal(NULL)
    pbe_actual <- reactiveVal(NULL)

    # --- Plantillas de árboles ---------------------------------------------
    plantillas_arbol <- list(
      centipede = function() {
        nodos <- list(
          nuevo_nodo_decision("r", 1, c("A", "B"), list("t1", "n2")),
          nuevo_nodo_terminal("t1", c(1, 1)),
          nuevo_nodo_decision("n2", 2, c("C", "D"), list("t2", "t3")),
          nuevo_nodo_terminal("t2", c(2, 2)),
          nuevo_nodo_terminal("t3", c(3, 0))
        )
        nuevo_juego_dinamico_completo(nodos, raiz = "r")
      },
      ultimatum = function() {
        nodos <- list(
          nuevo_nodo_decision("r", 1, c("justa", "injusta"), list("n_justa", "n_injusta")),
          nuevo_nodo_decision("n_justa", 2, c("aceptar", "rechazar"), list("t1", "t2")),
          nuevo_nodo_terminal("t1", c(5, 5)),
          nuevo_nodo_terminal("t2", c(0, 0)),
          nuevo_nodo_decision("n_injusta", 2, c("aceptar", "rechazar"), list("t3", "t4")),
          nuevo_nodo_terminal("t3", c(9, 1)),
          nuevo_nodo_terminal("t4", c(0, 0))
        )
        nuevo_juego_dinamico_completo(nodos, raiz = "r")
      },
      entrada_salida = function() {
        # Entrante decide entrar o no; Incumbente decide pelear o acomodar
        nodos <- list(
          nuevo_nodo_decision("r", 2, c("entrar", "no_entrar"), list("n_pelear", "t_no")),
          nuevo_nodo_decision("n_pelear", 1, c("pelear", "acomodar"), list("t_pelear", "t_acomodar")),
          nuevo_nodo_terminal("t_pelear", c(-1, -1)),
          nuevo_nodo_terminal("t_acomodar", c(2, 1)),
          nuevo_nodo_terminal("t_no", c(0, 5))
        )
        nuevo_juego_dinamico_completo(nodos, raiz = "r")
      },
      coordinacion_dinamica = function() {
        nodos <- list(
          nuevo_nodo_decision("r", 1, c("A", "B"), list("n2", "t_b")),
          nuevo_nodo_decision("n2", 2, c("A", "B"), list("t_aa", "t_ab")),
          nuevo_nodo_terminal("t_aa", c(2, 2)),
          nuevo_nodo_terminal("t_ab", c(0, 0)),
          nuevo_nodo_terminal("t_b", c(1, 1))
        )
        nuevo_juego_dinamico_completo(nodos, raiz = "r")
      }
    )

    # --- Cargar plantilla de árbol -----------------------------------------
    observeEvent(input$aplicar_plantilla, {
      nombre <- input$plantilla
      constructor <- plantillas_arbol[[nombre]]
      if (is.null(constructor)) {
        showNotification("Plantilla no encontrada.", type = "error")
        return()
      }
      juego <- constructor()
      juego_actual(juego)
      resultado_spe(NULL)
      publicar("juego_seleccionado",
               list(tipo = "dinamico", juego = juego, origen = "dinamicos"),
               modulo_id = "dinamicos")
    })

    # --- Renderizar árbol --------------------------------------------------
    output$arbol <- visNetwork::renderVisNetwork({
      juego <- juego_actual()
      if (is.null(juego)) {
        return(visNetwork::visNetwork(data.frame(id = 1, label = "Sin juego"),
                                      data.frame()))
      }
      graficar_arbol(juego)
    })

    # --- Detalles del juego ------------------------------------------------
    output$detalles_juego <- renderUI({
      juego <- juego_actual()
      if (is.null(juego)) {
        return(div(class = "alert alert-info", "Carga una plantilla para comenzar."))
      }
      n_nodos <- length(juego$nodos)
      n_decision <- sum(vapply(juego$nodos, function(n) n$tipo == "decision", logical(1)))
      n_terminal <- n_nodos - n_decision
      tagList(
        p(sprintf("Nodos totales: %d (decisión: %d, terminal: %d)",
                  n_nodos, n_decision, n_terminal)),
        p(sprintf("Raíz: %s", juego$raiz))
      )
    })

    # --- Calcular SPE ------------------------------------------------------
    observeEvent(input$calcular_spe, {
      juego <- juego_actual()
      if (is.null(juego)) {
        showNotification("Primero carga un juego.", type = "warning")
        return()
      }
      res <- tryCatch(backward_induction(juego), error = function(e) {
        showNotification(paste("Error:", e$message), type = "error")
        NULL
      })
      if (is.null(res)) return()
      resultado_spe(res)
      publicar("equilibrio_calculado",
               list(juego_id = "dinamico_actual", tipo_equilibrio = "spe",
                    equilibrio = res, es_unico = TRUE),
               modulo_id = "dinamicos")
      showNotification("SPE calculado.", type = "message")
    })

    # --- Resultados SPE ----------------------------------------------------
    output$res_spe <- renderUI({
      res <- resultado_spe()
      if (is.null(res)) return(div(class = "text-muted", "Pulsa 'Calcular SPE'."))
      tagList(
        div(class = "alert alert-success",
          strong(sprintf("SPE: acción '%s' en la raíz", res$spe)),
          p(sprintf("Pagos: (%s)", paste(sprintf("%g", res$pagos), collapse = ", ")))
        )
      )
    })

    output$arbol_spe <- visNetwork::renderVisNetwork({
      juego <- juego_actual()
      res <- resultado_spe()
      if (is.null(juego) || is.null(res)) {
        return(visNetwork::visNetwork(data.frame(id = 1, label = "Sin SPE"),
                                      data.frame()))
      }
      graficar_camino_equilibrio(juego, res)
    })

    output$tabla_spe <- renderUI({
      res <- resultado_spe()
      if (is.null(res)) return(NULL)
      tabla_estrategias_spe(res)
    })

    output$pagos_spe <- plotly::renderPlotly({
      res <- resultado_spe()
      if (is.null(res)) return(NULL)
      graficar_pagos_equilibrio(res)
    })

    # --- Juegos de señalización --------------------------------------------
    plantillas_senalizacion <- list(
      spence = function() {
        nuevo_juego_senalizacion(
          tipos = c("alto", "bajo"),
          prior = c(0.5, 0.5),
          mensajes = c("educacion", "sin_educacion"),
          acciones_receptor = c("contratar", "no_contratar"),
          pagos_emisor = function(tipo, msg, acc) {
            if (tipo == "alto") {
              if (msg == "educacion") if (acc == "contratar") 10 else 2
              else if (acc == "contratar") 6 else 4
            } else {
              if (msg == "educacion") if (acc == "contratar") 1 else -2
              else if (acc == "contratar") 3 else 0
            }
          },
          pagos_receptor = function(tipo, msg, acc) {
            if (acc == "contratar") {
              if (tipo == "alto") 5 else -3
            } else 0
          }
        )
      },
      entrada_tipos = function() {
        nuevo_juego_senalizacion(
          tipos = c("fuerte", "debil"),
          prior = c(0.5, 0.5),
          mensajes = c("lucha", "retirada"),
          acciones_receptor = c("entrar", "salir"),
          pagos_emisor = function(tipo, msg, acc) {
            if (tipo == "fuerte") {
              if (msg == "lucha") if (acc == "entrar") 10 else 2
              else 0
            } else {
              if (msg == "lucha") if (acc == "entrar") -5 else 0
              else 1
            }
          },
          pagos_receptor = function(tipo, msg, acc) {
            if (msg == "lucha") {
              if (acc == "entrar") if (tipo == "fuerte") 5 else -5
              else 0
            } else {
              if (acc == "entrar") 1 else 0
            }
          }
        )
      }
    )

    observeEvent(input$aplicar_senalizacion, {
      nombre <- input$plantilla_senalizacion
      constructor <- plantillas_senalizacion[[nombre]]
      if (is.null(constructor)) {
        showNotification("Plantilla de señalización no encontrada.", type = "error")
        return()
      }
      juego_senalizacion_actual(constructor())
      pbe_actual(NULL)
      showNotification(
        sprintf("Plantilla '%s' aplicada. Ahora puedes calcular el PBE.", nombre),
        type = "message"
      )
    })

    output$estado_plantilla_pbe <- renderUI({
      juego <- juego_senalizacion_actual()
      if (is.null(juego)) {
        return(div(class = "alert alert-info mt-3",
                   "Aplica una plantilla de señalización para configurar el juego."))
      }
      div(class = "alert alert-success mt-3",
        strong("Plantilla aplicada. "),
        sprintf("Tipos: %s. Mensajes: %s. Acciones del receptor: %s.",
                paste(juego$tipos, collapse = ", "),
                paste(juego$mensajes, collapse = ", "),
                paste(juego$acciones_receptor, collapse = ", ")),
        p(class = "mb-0 mt-2", "Pulsa “Calcular PBE” para obtener el equilibrio.")
      )
    })

    observeEvent(input$calcular_pbe, {
      js <- juego_senalizacion_actual()
      if (is.null(js)) {
        showNotification("Primero aplica una plantilla de señalización.", type = "warning")
        return()
      }
      res <- tryCatch(encontrar_pbe(js), error = function(e) {
        showNotification(paste("Error:", e$message), type = "error")
        NULL
      })
      if (is.null(res)) return()
      if (res$n_pbe == 0) {
        showNotification("No se encontraron PBE.", type = "warning")
        return()
      }
      pbe_actual(res$pbe[[1]])
      showNotification(sprintf("%d PBE encontrados. Mostrando el primero.", res$n_pbe),
                       type = "message")
    })

    output$res_pbe <- renderUI({
      pbe <- pbe_actual()
      if (is.null(pbe)) return(div(class = "text-muted", "Pulsa 'Calcular PBE'."))
      tagList(
        div(class = "alert alert-success", strong("PBE encontrado")),
        h6("Estrategia del emisor:"),
        tags$ul(lapply(names(pbe$estrategia_emisor), function(t) {
          tags$li(sprintf("%s → %s", t, pbe$estrategia_emisor[[t]]))
        })),
        h6("Estrategia del receptor:"),
        tags$ul(lapply(names(pbe$estrategia_receptor), function(m) {
          tags$li(sprintf("%s → %s", m, pbe$estrategia_receptor[[m]]))
        }))
      )
    })

    output$plot_creencias <- plotly::renderPlotly({
      js <- juego_senalizacion_actual()
      pbe <- pbe_actual()
      if (is.null(js) || is.null(pbe)) return(NULL)
      graficar_creencias(js, pbe)
    })

    output$plot_emisor <- plotly::renderPlotly({
      js <- juego_senalizacion_actual()
      pbe <- pbe_actual()
      if (is.null(js) || is.null(pbe)) return(NULL)
      graficar_estrategia_emisor(js, pbe)
    })

    output$plot_receptor <- plotly::renderPlotly({
      js <- juego_senalizacion_actual()
      pbe <- pbe_actual()
      if (is.null(js) || is.null(pbe)) return(NULL)
      graficar_estrategia_receptor(js, pbe)
    })

    # --- Refinamientos -----------------------------------------------------
    observeEvent(input$aplicar_ic, {
      js <- juego_senalizacion_actual()
      pbe <- pbe_actual()
      if (is.null(js) || is.null(pbe)) {
        showNotification("Primero calcula un PBE.", type = "warning")
        return()
      }
      res <- tryCatch(intuitive_criterion(js, pbe), error = function(e) NULL)
      output$res_ic <- renderUI({
        if (is.null(res)) return(div(class = "alert alert-danger", "Error al aplicar IC."))
        tagList(
          div(class = "alert alert-info",
            strong("Mensajes eliminados por Intuitive Criterion:"),
            p(if (length(res$mensajes_eliminados) == 0) "Ninguno"
              else paste(res$mensajes_eliminados, collapse = ", "))
          ),
          p(sprintf("¿Sobrevive el PBE? %s", if (res$sobrevive) "Sí" else "No"))
        )
      })
    })

    observeEvent(input$aplicar_d1, {
      js <- juego_senalizacion_actual()
      pbe <- pbe_actual()
      if (is.null(js) || is.null(pbe)) {
        showNotification("Primero calcula un PBE.", type = "warning")
        return()
      }
      res <- tryCatch(d1(js, pbe), error = function(e) NULL)
      output$res_d1 <- renderUI({
        if (is.null(res)) return(div(class = "alert alert-danger", "Error al aplicar D1."))
        tagList(
          div(class = "alert alert-info",
            strong("Tipos eliminados por D1:"),
            tags$ul(lapply(names(res$tipos_eliminados), function(m) {
              tags$li(sprintf("%s: %s", m,
                              paste(res$tipos_eliminados[[m]], collapse = ", ")))
            }))
          ),
          p(sprintf("¿Sobrevive el PBE? %s", if (res$sobrevive) "Sí" else "No"))
        )
      })
    })

    observeEvent(input$aplicar_d2, {
      js <- juego_senalizacion_actual()
      pbe <- pbe_actual()
      if (is.null(js) || is.null(pbe)) {
        showNotification("Primero calcula un PBE.", type = "warning")
        return()
      }
      res <- tryCatch(d2(js, pbe), error = function(e) NULL)
      output$res_d2 <- renderUI({
        if (is.null(res)) return(div(class = "alert alert-danger", "Error al aplicar D2."))
        tagList(
          div(class = "alert alert-info",
            strong("Tipos eliminados por D2:"),
            tags$ul(lapply(names(res$tipos_eliminados), function(m) {
              tags$li(sprintf("%s: %s", m,
                              paste(res$tipos_eliminados[[m]], collapse = ", ")))
            }))
          ),
          p(sprintf("¿Sobrevive el PBE? %s", if (res$sobrevive) "Sí" else "No"))
        )
      })
    })

    # --- Subastas ----------------------------------------------------------
    observeEvent(input$simular_subastas, {
      n <- input$n_postores
      ns <- input$n_simulaciones

      res_primero <- tryCatch(subasta_primer_precio(n, ns), error = function(e) NULL)
      res_segundo <- tryCatch(subasta_segundo_precio(n, n_simulaciones = ns),
                              error = function(e) NULL)

      output$res_subasta_primero <- renderUI({
        if (is.null(res_primero)) return(div(class = "alert alert-danger", "Error."))
        tagList(
          p(sprintf("Ganancia esperada: %.4f", res_primero$ganancia_esperada)),
          p(sprintf("Desviación estándar: %.4f", res_primero$ganancia_sd)),
          p(sprintf("Estrategia: %s", res_primero$estrategia))
        )
      })

      output$res_subasta_segundo <- renderUI({
        if (is.null(res_segundo)) return(div(class = "alert alert-danger", "Error."))
        tagList(
          p(sprintf("Ganancia esperada: %.4f", res_segundo$ganancia_esperada)),
          p(sprintf("Desviación estándar: %.4f", res_segundo$ganancia_sd)),
          p(sprintf("Estrategia: %s", res_segundo$estrategia))
        )
      })
    })

    # --- Teoría ------------------------------------------------------------
    render_tex_dinamico <- function(archivo) {
      renderUI({
        ruta <- file.path("modulos", "dinamicos", "teoria", archivo)
        contenido <- leer_tex(ruta)
        renderizar_latex(contenido)
      })
    }

        # --- Ejercicios --------------------------------------------------------
    output$ejercicios_dinamicos_ui <- renderUI({
      tagList(
        h4("Ejercicios de juegos dinámicos"),
        selectInput(
          session$ns("ejercicio_din_id"),
          "Selecciona un ejercicio",
          choices = listar_ejercicios_dinamicos(),
          selectize = FALSE
        ),
        uiOutput(session$ns("ejercicio_din_enunciado")),
        textInput(session$ns("respuesta_din_usuario"), "Tu respuesta:"),
        actionButton(session$ns("verificar_din_respuesta"), "Verificar", class = "btn-primary"),
        uiOutput(session$ns("feedback_din_ejercicio"))
      )
    })

    output$ejercicio_din_enunciado <- renderUI({
      req(input$ejercicio_din_id)
      ej <- obtener_ejercicio_dinamico(input$ejercicio_din_id)
      if (is.null(ej)) return(NULL)
      renderizar_latex(ej$enunciado)
    })

    observeEvent(input$verificar_din_respuesta, {
      req(input$ejercicio_din_id, input$respuesta_din_usuario)
      ej <- obtener_ejercicio_dinamico(input$ejercicio_din_id)
      if (is.null(ej)) return()

      juego <- if (is.function(ej$construir_juego)) ej$construir_juego() else ej$juego
      sol <- ej$solucion(juego)
      correcto <- ej$comparador(input$respuesta_din_usuario, sol)
      msg <- ej$feedback(correcto, input$respuesta_din_usuario, sol)

      output$feedback_din_ejercicio <- renderUI({
        div(class = if (correcto) "alert alert-success" else "alert alert-danger", msg)
      })
    })

    output$tex_spe          <- render_tex_dinamico("spe.tex")
    output$tex_pbe          <- render_tex_dinamico("pbe.tex")
    output$tex_refinamientos <- render_tex_dinamico("refinamientos.tex")
    output$tex_subastas     <- render_tex_dinamico("subastas.tex")
  })
}