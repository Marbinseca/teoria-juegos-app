# =============================================================================
# cargador.R
# Carga y valida los juegos clásicos desde datos/juegos_clasicos/*.json.
# =============================================================================

.estado_cargador_catalogo <- new.env(parent = emptyenv())
.estado_cargador_catalogo$archivos_vacios_reportados <- character()

#' Ruta base del catálogo
ruta_catalogo <- function() {
  candidatos <- c(
    file.path("datos", "juegos_clasicos"),
    file.path("..", "datos", "juegos_clasicos"),
    file.path("..", "..", "datos", "juegos_clasicos")
  )
  for (dir in candidatos) {
    if (dir.exists(dir)) return(dir)
  }
  candidatos[[1]]
}

#' Listar archivos JSON del catálogo
listar_archivos_catalogo <- function() {
  dir <- ruta_catalogo()
  if (!dir.exists(dir)) return(character())
  list.files(dir, pattern = "\\.json$", full.names = TRUE)
}

#' Cargar un juego desde JSON
#' @param ruta character
#' @return list con el juego y metadatos
cargar_juego_json <- function(ruta) {
  if (!file.exists(ruta)) stop(sprintf("No existe: %s", ruta))
  datos <- jsonlite::read_json(ruta, simplifyVector = TRUE)
  datos
}

#' Cargar todo el catálogo
#' @return list de juegos indexados por id
cargar_catalogo <- function() {
  archivos <- listar_archivos_catalogo()
  catalogo <- list()
  archivos_vacios <- character()
  for (f in archivos) {
    if (isTRUE(file.info(f)$size == 0)) {
      archivos_vacios <- c(archivos_vacios, basename(f))
      next
    }

    tryCatch({
      j <- cargar_juego_json(f)
      id <- j$id
      if (is.null(id)) id <- tools::file_path_sans_ext(basename(f))
      catalogo[[id]] <- j
    }, error = function(e) {
      log_warn(sprintf("Error cargando %s: %s", f, e$message))
    })
  }
  if (length(archivos_vacios) > 0) {
    nuevos <- setdiff(archivos_vacios,
                      .estado_cargador_catalogo$archivos_vacios_reportados)
    if (length(nuevos) > 0) {
      log_warn(sprintf("Archivos JSON vacíos omitidos del catálogo: %s",
                       paste(nuevos, collapse = ", ")))
      .estado_cargador_catalogo$archivos_vacios_reportados <-
        union(.estado_cargador_catalogo$archivos_vacios_reportados, nuevos)
    }
  }
  catalogo
}

#' Convertir un juego del catálogo a JuegoEstatico / JuegoDinamico / etc.
#' @param juego_catalogo list (entrada del catálogo)
#' @return objeto Juego
construir_juego_desde_catalogo <- function(juego_catalogo) {
  tipo <- juego_catalogo$tipo
  if (tipo == "estatico") {
    # Convertir pagos a matrices
    pagos <- lapply(juego_catalogo$pagos, function(m) {
      do.call(rbind, lapply(m, function(fila) unlist(fila)))
    })
    nuevo_juego_estatico(
      jugadores = unlist(juego_catalogo$jugadores),
      estrategias = juego_catalogo$estrategias,
      pagos = pagos,
      metadatos = juego_catalogo$metadatos
    )
  } else if (tipo == "dinamico") {
    # Reconstruir nodos
    nodos <- lapply(juego_catalogo$nodos, function(n) {
      if (n$tipo == "decision") {
        nuevo_nodo_decision(n$id, n$jugador, unlist(n$acciones), n$hijos)
      } else {
        nuevo_nodo_terminal(n$id, unlist(n$pagos))
      }
    })
    nuevo_juego_dinamico_completo(
      nodos,
      raiz = juego_catalogo$raiz,
      conjuntos_informacion = juego_catalogo$conjuntos_informacion %||% list(),
      creencias = juego_catalogo$creencias %||% list(),
      metadatos = juego_catalogo$metadatos %||% list()
    )
  } else {
    stop(sprintf("Tipo de juego no soportado en catálogo: %s", tipo))
  }
}