# =============================================================================
# app.R
# Punto de entrada de la aplicación Shiny.
# NO se modifica al añadir módulos nuevos: el auto-descubrimiento hace el resto.
# =============================================================================

library(shiny)
library(bslib)
library(magrittr)

# --- Cargar núcleo ----------------------------------------------------------

source("R/logger.R")
source("R/utilidades.R")
source("R/validaciones.R")
source("R/esquema_datos.R")
source("R/config_global.R")
source("R/registro.R")
source("R/bus_eventos.R")
source("R/carga_modulos.R")
source("R/render_latex.R")

# --- Inicializar sistema ----------------------------------------------------

cargar_configuracion("datos/config")
inicializar_registro()
inicializar_bus(vocabulario = obtener_vocabulario())

manifiestos <- cargar_todos_los_modulos(
  ruta_modulos = "modulos",
  esquema = obtener_esquema()
)

dependencias_ok <- verificar_dependencias()
if (!isTRUE(dependencias_ok)) {
  log_warn("Se encontraron dependencias de módulos no satisfechas; consulte el registro")
}

for (m in manifiestos) {
  cargar_motores_modulo(m)
}

for (m in manifiestos) {
  cargar_visualizaciones_modulo(m)
}

for (m in manifiestos) {
  cargar_ejercicios_modulo(m)
}

inicializar_registro_ejercicios()
descubrir_ejercicios_modulos()

for (m in manifiestos) {
  cargar_catalogo_modulo(m)
}

# --- Módulos activos --------------------------------------------------------

modulos_activos <- Filter(
  function(m) isTRUE(m$activo),
  listar_modulos_ordenados()
)

grupos_modulos <- list(
  "Inicio" = c("inicio"),
  "Teoría y aprendizaje" = c("teoria", "estaticos", "dinamicos", "repetidos", "evolutivos"),
  "Análisis y herramientas" = c("biblioteca", "laboratorio", "ejercicios", "informe"),
  "Sistema" = c("config")
)

.modulos_app <- modulos_activos

obtener_modulos_app <- function() {
  if (exists(".modulos_app", envir = globalenv(), inherits = FALSE)) {
    get(".modulos_app", envir = globalenv(), inherits = FALSE)
  } else {
    listar_modulos_ordenados()
  }
}

# --- Tema con CSS propio integrado ------------------------------------------

reglas_css <- paste(
  readLines("www/css/estilos_globales.css", warn = FALSE),
  collapse = "\n"
)

tema_app <- bslib::bs_theme(
  version = 5,
  bootswatch = obtener_clave("app.tema", "flatly")
) %>%
  bslib::bs_add_rules(reglas_css)

# --- UI global --------------------------------------------------------------

ui <- fluidPage(
  theme = tema_app,

  tags$head(
    tags$link(rel = "stylesheet", href = "css/temas.css"),
    tags$script(src = "js/mathjax_config.js"),
    tags$script(src = obtener_clave("latex.cdn")),
    tags$script(src = "js/utilidades.js"),
    tags$title(obtener_clave("app.nombre", "Teoría de Juegos"))
  ),

  div(class = "container-fluid app-layout",
    div(class = "row g-0",
      tags$aside(class = "col-12 col-lg-2 app-sidebar",
        div(class = "sidebar-brand",
          icon("gamepad"),
          div(class = "sidebar-brand-text",
            strong(obtener_clave("app.nombre", "Teoría de Juegos")),
            tags$small("Navegación")
          )
        ),
        div(class = "sidebar-groups",
          lapply(names(grupos_modulos), function(nombre_grupo) {
            ids_grupo <- grupos_modulos[[nombre_grupo]]
            modulos_grupo <- lapply(ids_grupo, function(id) {
              Filter(function(m) identical(m$id, id), modulos_activos)
            })
            modulos_grupo <- unlist(modulos_grupo, recursive = FALSE)

            if (length(modulos_grupo) == 0) return(NULL)

            div(class = "sidebar-group",
              h6(class = "sidebar-group-title", nombre_grupo),
              lapply(modulos_grupo, function(m) {
                actionLink(
                  inputId = paste0("abrir_", m$id),
                  label = tagList(
                    if (!is.null(m$icono) && nzchar(m$icono)) icon(m$icono) else icon("cube"),
                    span(m$nombre)
                  ),
                  class = paste(
                    "sidebar-link",
                    if (identical(m$id, "inicio")) "active" else ""
                  )
                )
              })
            )
          })
        )
      ),
      tags$main(class = "col-12 col-lg-10 app-content",
        do.call(
          bslib::navset_hidden,
          c(
            list(id = "nav_principal"),
            unname(lapply(modulos_activos, function(m) {
              bslib::nav_panel(
                title = m$nombre,
                value = m$id,
                uiOutput(paste0("ui_modulo_", m$id))
              )
            }))
          )
        )
      )
    )
  )
)

# --- Server global ----------------------------------------------------------

server <- function(input, output, session) {

  for (m in modulos_activos) {
    local({
      modulo <- m
      id <- modulo$id

      observeEvent(input[[paste0("abrir_", id)]], {
        bslib::nav_select("nav_principal", selected = id, session = session)
        session$sendCustomMessage("sidebar-active", id)
      }, ignoreInit = TRUE)

      output[[paste0("ui_modulo_", id)]] <- renderUI({
        ui_fn <- cargar_ui_modulo(modulo)
        ui_fn(id)
      })

      server_fn <- cargar_server_modulo(modulo)
      if ("modulos" %in% names(formals(server_fn))) {
        server_fn(id, modulos = obtener_modulos_app())
      } else {
        server_fn(id)
      }
    })
  }

  observeEvent(input$nav_principal, {
    session$sendCustomMessage("sidebar-active", input$nav_principal)
    publicar("navegacion_cambiada",
             list(seccion_anterior = NULL, seccion_nueva = input$nav_principal),
             modulo_id = "sistema")
  })
}

shinyApp(ui, server)