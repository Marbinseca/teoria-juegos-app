server <- function(id, modulos = NULL) {
  moduleServer(id, function(input, output, session) {
    output$panel_config_global <- renderUI({
      cfg <- obtener_config()
      if (is.null(cfg)) {
        tryCatch(
          cargar_configuracion("datos/config"),
          error = function(e) NULL
        )
        cfg <- obtener_config()
      }
      if (is.null(cfg)) return(div(class = "alert alert-warning", "Configuración no cargada."))

      aplanar <- function(x, prefijo = "") {
        resultado <- list()
        for (nombre in names(x)) {
          valor <- x[[nombre]]
          clave <- if (nzchar(prefijo)) paste0(prefijo, ".", nombre) else nombre
          if (is.list(valor) && !is.null(names(valor))) {
            resultado <- c(resultado, aplanar(valor, clave))
          } else if (is.null(valor)) {
            resultado[[clave]] <- ""
          } else {
            resultado[[clave]] <- paste(as.character(unlist(valor)), collapse = ", ")
          }
        }
        resultado
      }

      plano <- aplanar(cfg)
      filas <- lapply(seq_along(plano), function(i) {
        tags$tr(
          tags$td(tags$code(names(plano)[i])),
          tags$td(if (nzchar(plano[[i]])) plano[[i]] else tags$em("vacío"))
        )
      })

      tagList(
        div(class = "d-flex justify-content-between align-items-center mb-3",
          h4(class = "mb-0", "Configuración actual"),
          tags$span(class = "badge bg-success", "Cargada")
        ),
        div(class = "table-responsive",
          tags$table(
            class = "table table-striped table-hover align-middle",
            tags$thead(tags$tr(tags$th("Clave"), tags$th("Valor"))),
            tags$tbody(filas)
          )
        )
      )
    })

    output$panel_estado_modulos <- renderUI({
      mods <- modulos
      if (length(mods) == 0) mods <- listar_modulos_ordenados()
      if (length(mods) == 0) return(div(class = "alert alert-warning", "No hay módulos cargados."))
      filas <- lapply(mods, function(m) {
        tags$tr(
          tags$td(m$id), tags$td(m$nombre), tags$td(m$version),
          tags$td(m$tipo), tags$td(m$orden),
          tags$td(paste(m$expone, collapse = ", ")),
          tags$td(paste(m$publica, collapse = ", "))
        )
      })
      tagList(
        h4(sprintf("Módulos cargados (%d)", length(mods))),
        tags$table(
          class = "table table-striped table-hover",
          tags$thead(tags$tr(
            tags$th("ID"), tags$th("Nombre"), tags$th("Versión"),
            tags$th("Tipo"), tags$th("Orden"),
            tags$th("Expone"), tags$th("Publica")
          )),
          tags$tbody(filas)
        )
      )
    })

    output$panel_historial_eventos <- renderUI({
      historial <- obtener_historial()
      if (length(historial) == 0) return(div(class = "alert alert-info", "No hay eventos registrados aún."))
      historial_reciente <- tail(historial, 50)
      filas <- lapply(rev(historial_reciente), function(e) {
        tags$tr(
          tags$td(format(e$timestamp, "%H:%M:%S")),
          tags$td(e$evento),
          tags$td(if (!is.null(e$modulo_id)) e$modulo_id else "-"),
          tags$td(paste(names(e$payload), collapse = ", "))
        )
      })
      tagList(
        h4(sprintf("Últimos %d eventos", length(historial_reciente))),
        tags$table(
          class = "table table-sm table-striped",
          tags$thead(tags$tr(
            tags$th("Hora"), tags$th("Evento"),
            tags$th("Módulo"), tags$th("Payload")
          )),
          tags$tbody(filas)
        )
      )
    })
  })
}