# =============================================================================
# Server del módulo 'inicio'
# =============================================================================

server <- function(id, modulos = NULL) {
  moduleServer(id, function(input, output, session) {

    # --- Panel: Bienvenida -------------------------------------------------
    output$panel_bienvenida <- renderUI({
      tagList(
        div(class = "alert alert-info",
          h4("¿Qué puedes hacer aquí?"),
          tags$ul(
            tags$li("Construir juegos estáticos, dinámicos, repetidos y evolutivos."),
            tags$li("Calcular equilibrios: Nash puro/mixto, SPE, PBE, ESS."),
            tags$li("Aplicar refinamientos: Intuitive Criterion, D1/D2, trembling hand."),
            tags$li("Simular dinámicas evolutivas y procesos de Moran."),
            tags$li("Resolver ejercicios con verificación automática."),
            tags$li("Exportar informes con teoría y resultados.")
          )
        ),
        div(class = "alert alert-success",
          h4("Una herramienta para el análisis estratégico"),
          p("Esta aplicación integra los conceptos fundamentales y avanzados de la teoría de juegos
             en un entorno interactivo diseñado para la investigación, la docencia y el análisis económico."),
          p("A diferencia de una calculadora, la app no solo calcula equilibrios: explica las condiciones
             teóricas que los sustentan, permite explorar su sensibilidad a los parámetros y ofrece
             visualizaciones que facilitan la interpretación económica de los resultados."),
          p("Puedes utilizarla para:"),
          tags$ul(
            tags$li("Analizar juegos clásicos y personalizados en forma normal y extensiva."),
            tags$li("Estudiar la sostenibilidad de la cooperación y el papel del factor de descuento."),
            tags$li("Explorar dinámicas evolutivas y estabilidad de estrategias."),
            tags$li("Resolver ejercicios con retroalimentación conceptual y generar informes reproducibles.")
          )
        ),
        div(class = "alert alert-secondary",
          h4("Flujo de trabajo sugerido"),
          tags$ol(
            tags$li("Carga un juego desde la Biblioteca o constrúyelo en el módulo correspondiente."),
            tags$li("Calcula los equilibrios y revisa los resultados y las visualizaciones."),
            tags$li("Explora la sensibilidad de los resultados a los parámetros en el Laboratorio."),
            tags$li("Consulta la Teoría para fundamentar conceptualmente cada resultado."),
            tags$li("Practica con los Ejercicios y exporta un Informe con los hallazgos.")
          )
        )
      )
    })

    # --- Panel: Mapa conceptual --------------------------------------------
    output$panel_mapa <- renderUI({
      tagList(
        h4("Mapa conceptual de la teoría de juegos"),
        div(class = "mapa-conceptual",
          tags$ul(class = "list-group",
            tags$li(class = "list-group-item",
              tags$strong("1. Juegos estáticos (forma normal)"),
              tags$p("Dominancia, eliminación iterativa, Nash puro y mixto, minimax, trembling hand.")
            ),
            tags$li(class = "list-group-item",
              tags$strong("2. Juegos dinámicos (forma extensiva)"),
              tags$p("Inducción hacia atrás, SPE, PBE, Intuitive Criterion, D1/D2, subastas.")
            ),
            tags$li(class = "list-group-item",
              tags$strong("3. Juegos repetidos"),
              tags$p("Folk Theorem, δ crítico, optimal penal codes, juegos finitos.")
            ),
            tags$li(class = "list-group-item",
              tags$strong("4. Juegos evolutivos"),
              tags$p("Replicador, ESS, mutación-selección, proceso de Moran.")
            )
          )
        )
      )
    })

    # --- Panel: Módulos disponibles ----------------------------------------
    output$panel_modulos <- renderUI({
      mods_usar <- if (!is.null(modulos)) modulos else listar_modulos_ordenados()
      if (length(mods_usar) == 0) {
        return(div(class = "alert alert-warning", "No hay módulos cargados."))
      }

      tarjetas <- lapply(mods_usar, function(m) {
        div(class = "card mb-3",
          div(class = "card-body",
            h5(class = "card-title",
               if (!is.null(m$icono)) icon(m$icono) else NULL,
               " ", m$nombre,
               tags$small(class = "text-muted", paste0(" v", m$version))
            ),
            p(class = "card-text", m$descripcion),
            tags$div(
              tags$span(class = "badge bg-secondary me-1", paste("Tipo:", m$tipo)),
              tags$span(class = "badge bg-info me-1", paste("Orden:", m$orden)),
              tags$span(class = "badge bg-primary", paste("ID:", m$id)),
              if (!is.null(m$activo) && isTRUE(m$activo)) {
                tags$span(class = "badge bg-success", "Activo")
              } else {
                tags$span(class = "badge bg-warning", "Inactivo")
              }
            )
          )
        )
      })

      tagList(
        h4(sprintf("Módulos disponibles (%d)", length(mods_usar))),
        p("Cada módulo cubre una familia de juegos o una herramienta de análisis. Selecciona uno en la barra lateral para comenzar."),
        tarjetas
      )
    })

    # --- Panel: Teoría introductoria ---------------------------------------
    output$panel_teoria <- renderUI({
      ruta_tex <- file.path("modulos", "inicio", "teoria", "introduccion.tex")
      contenido <- leer_tex(ruta_tex)
      renderizar_latex(contenido)
    })
  })
}