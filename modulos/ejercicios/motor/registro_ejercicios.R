# =============================================================================
# registro_ejercicios.R
# Registro central de ejercicios aportados por todos los módulos.
# =============================================================================

.estado_ejercicios <- new.env(parent = emptyenv())
.estado_ejercicios$ejercicios <- list()
.estado_ejercicios$inicializado <- FALSE

#' Inicializar registro de ejercicios
inicializar_registro_ejercicios <- function() {
  .estado_ejercicios$ejercicios <- list()
  .estado_ejercicios$inicializado <- TRUE
  invisible(TRUE)
}

#' Registrar una lista de ejercicios
#' @param ejercicios list de ejercicios (cada uno con id, tipo, etc.)
#' @param modulo_origen character
registrar_ejercicios <- function(ejercicios, modulo_origen) {
  for (ej in ejercicios) {
    if (is.null(ej$id)) next
    if (is.null(ej$titulo) || length(ej$titulo) != 1L ||
        is.na(ej$titulo) || !nzchar(trimws(ej$titulo))) {
      ej$titulo <- ej$id
    }
    ej$modulo_origen <- modulo_origen
    .estado_ejercicios$ejercicios[[ej$id]] <- ej
  }
  log_info(sprintf("Ejercicios registrados de '%s': %d",
                   modulo_origen, length(ejercicios)))
  invisible(TRUE)
}

#' Obtener un ejercicio por id
obtener_ejercicio <- function(id) {
  .estado_ejercicios$ejercicios[[id]]
}

#' Listar todos los ejercicios
listar_todos_ejercicios <- function() {
  .estado_ejercicios$ejercicios
}

#' Listar ejercicios por módulo de origen
listar_ejercicios_por_modulo <- function(modulo_origen) {
  Filter(function(ej) identical(ej$modulo_origen, modulo_origen),
         .estado_ejercicios$ejercicios)
}

#' Listar ejercicios por tipo
listar_ejercicios_por_tipo <- function(tipo) {
  Filter(function(ej) identical(ej$tipo, tipo),
         .estado_ejercicios$ejercicios)
}

#' Autodescubrimiento: buscar ejercicios en todos los módulos
#' @return list de ejercicios registrados
descubrir_ejercicios_modulos <- function() {
  carpetas <- list.dirs("modulos", recursive = FALSE, full.names = TRUE)
  for (carpeta in carpetas) {
    if (!file.exists(file.path(carpeta, "manifiesto.R"))) next
    ruta_ej <- file.path(carpeta, "ejercicios", "biblioteca.R")
    if (file.exists(ruta_ej)) {
      tryCatch({
        env <- new.env(parent = globalenv())
        source(ruta_ej, local = env)
        # Buscar objetos que empiecen con "ejercicios_"
        objetos <- ls(env)
        for (obj in objetos) {
          if (grepl("^ejercicios_", obj)) {
            lista <- get(obj, envir = env)
            if (is.list(lista)) {
              registrar_ejercicios(lista, basename(carpeta))
            }
          }
        }
      }, error = function(e) {
        log_warn(sprintf("Error descubriendo ejercicios de '%s': %s",
                         basename(carpeta), e$message))
      })
    }
  }
  invisible(TRUE)
}