# =============================================================================
# Server del módulo 'teoria'
# =============================================================================

server <- function(id) {
  moduleServer(id, function(input, output, session) {

    # Helper para renderizar un archivo .tex
    render_tex <- function(nombre_archivo) {
      renderUI({
        ruta <- file.path("modulos", "teoria", "teoria", nombre_archivo)
        contenido <- leer_tex(ruta)
        publicar("teoria_renderizada",
                 list(modulo = "teoria", seccion = nombre_archivo, latex = contenido),
                 modulo_id = "teoria")
        renderizar_latex(contenido)
      })
    }

    output$tex_conceptos_basicos <- render_tex("conceptos_basicos.tex")
    output$tex_forma_normal     <- render_tex("forma_normal.tex")
    output$tex_forma_extensiva  <- render_tex("forma_extensiva.tex")
    output$tex_nash              <- render_tex("equilibrio_nash.tex")
    output$tex_refinamientos    <- render_tex("refinamientos.tex")
    output$tex_repetidos        <- render_tex("juegos_repetidos.tex")
    output$tex_evolutivos       <- render_tex("juegos_evolutivos.tex")
  })
}