# =============================================================================
# Server del módulo 'informe'
# =============================================================================

server <- function(id) {
  moduleServer(id, function(input, output, session) {

    # --- Suscripción al bus ------------------------------------------------
    suscribir("juego_seleccionado", function(payload) {
      if (!is.null(payload$juego)) agregar_juego_informe(payload$juego)
    }, id_suscriptor = paste0("informe_juego_", id))

    suscribir("equilibrio_calculado", function(payload) {
      agregar_equilibrio_informe(payload)
    }, id_suscriptor = paste0("informe_eq_", id))

    suscribir("ejercicio_resuelto", function(payload) {
      agregar_ejercicio_informe(payload)
    }, id_suscriptor = paste0("informe_ej_", id))

    suscribir("teoria_renderizada", function(payload) {
      agregar_teoria_informe(payload$seccion, payload$latex)
    }, id_suscriptor = paste0("informe_teo_", id))

    # --- Secciones seleccionadas -------------------------------------------
    secciones_seleccionadas <- reactive({
      s <- character()
      if (isTRUE(input$sec_juego)) s <- c(s, "juego")
      if (isTRUE(input$sec_equilibrios)) s <- c(s, "equilibrios")
      if (isTRUE(input$sec_teoria)) s <- c(s, "teoria")
      if (isTRUE(input$sec_ejercicios)) s <- c(s, "ejercicios")
      s
    })

    # --- Estado del informe ------------------------------------------------
    output$estado_informe <- renderUI({
      est <- obtener_estado_informe()
      tagList(
        p(sprintf("Juego actual: %s", if (is.null(est$juego)) "No" else "Sí")),
        p(sprintf("Equilibrios calculados: %d", length(est$equilibrios))),
        p(sprintf("Ejercicios resueltos: %d", length(est$ejercicios))),
        p(sprintf("Secciones de teoría: %d", length(est$teoria)))
      )
    })

    # --- Previsualización --------------------------------------------------
    output$preview_informe <- renderUI({
      input$actualizar_informe
      html <- generar_html_informe(secciones_seleccionadas())
      tagList(
        tags$div(class = "informe-preview", HTML(html)),
        tags$script(HTML("
          if (window.MathJax && MathJax.typesetPromise) {
            MathJax.typesetPromise();
          }
        "))
      )
    })

    # --- Exportar ----------------------------------------------------------
    observeEvent(input$exportar, {
      formato <- input$formato
      nombre <- input$nombre_archivo
      ext <- switch(formato, html = ".html", latex = ".tex", pdf = ".pdf")
      ruta <- file.path("informes", paste0(nombre, ext))
      dir.create("informes", showWarnings = FALSE)

      res <- tryCatch({
        switch(formato,
          "html" = exportar_html(ruta, secciones_seleccionadas()),
          "latex" = exportar_latex(ruta, secciones_seleccionadas()),
          "pdf" = exportar_pdf(ruta, secciones_seleccionadas())
        )
        TRUE
      }, error = function(e) {
        showNotification(paste("Error al exportar:", e$message), type = "error")
        FALSE
      })

      if (res) {
        publicar("informe_solicitado",
                 list(
                   formato = formato,
                   ruta = ruta,
                   secciones = secciones_seleccionadas(),
                   incluir_codigo = isTRUE(obtener_clave("informe.incluir_codigo_default", FALSE))
                 ),
                 modulo_id = "informe")
        output$res_exportacion <- renderUI({
          div(class = "alert alert-success",
              strong("Informe exportado."),
              p(sprintf("Ruta: %s", ruta)))
        })
      }
    })
  })
}