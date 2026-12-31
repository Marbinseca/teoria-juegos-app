# =============================================================================
# carga_modulos.R
# Auto-descubrimiento y carga de módulos.
# Escanea la carpeta 'modulos/', lee cada manifiesto.R, valida y registra.
# =============================================================================

#' Descubrir módulos en una carpeta
#' @param ruta_modulos character (por defecto "modulos")
#' @return character vector con ids de módulos descubiertos
descubrir_modulos <- function(ruta_modulos = "modulos") {
  if (!dir.exists(ruta_modulos)) {
    log_warn(sprintf("Carpeta de módulos no existe: %s", ruta_modulos))
    return(character())
  }

  carpetas <- list.dirs(ruta_modulos, recursive = FALSE, full.names = TRUE)
  ids <- character()

  for (carpeta in carpetas) {
    manifiesto_path <- file.path(carpeta, "manifiesto.R")
    if (file.exists(manifiesto_path)) {
      ids <- c(ids, basename(carpeta))
    } else {
      log_warn(sprintf("Carpeta sin manifiesto.R: %s", carpeta))
    }
  }

  log_info(sprintf("Módulos descubiertos: %d", length(ids)))
  ids
}

#' Cargar un manifiesto
#' @param ruta_modulo character
#' @return list con el manifiesto
cargar_manifiesto <- function(ruta_modulo) {
  manifiesto_path <- file.path(ruta_modulo, "manifiesto.R")
  if (!file.exists(manifiesto_path)) {
    stop(sprintf("No existe manifiesto.R en %s", ruta_modulo))
  }

  # Evaluar en un entorno aislado para no contaminar el global
  env <- new.env(parent = globalenv())
  tryCatch({
    source(manifiesto_path, local = env)
  }, error = function(e) {
    stop(sprintf("Error cargando manifiesto %s: %s", manifiesto_path, e$message))
  })

  # El manifiesto debe llamarse 'manifiesto'
  if (!exists("manifiesto", envir = env)) {
    stop(sprintf("El archivo %s no define un objeto 'manifiesto'", manifiesto_path))
  }
  get("manifiesto", envir = env)
}

#' Cargar todos los módulos
#' @param ruta_modulos character
#' @param esquema list con el esquema de manifiesto
#' @return list de manifiestos cargados
cargar_todos_los_modulos <- function(ruta_modulos = "modulos", esquema) {
  ids <- descubrir_modulos(ruta_modulos)
  manifiestos <- list()
  errores <- list()

  for (id in ids) {
    ruta <- file.path(ruta_modulos, id)
    tryCatch({
      m <- cargar_manifiesto(ruta)
      validar_manifiesto(m, esquema)

      # Verificar que el id coincide con la carpeta
      if (m$id != id) {
        log_warn(sprintf("Manifiesto '%s' con id '%s' no coincide con carpeta", id, m$id))
      }

      # Añadir ruta del módulo al manifiesto (útil para cargar UI/server/teoría)
      m$.ruta <- ruta

      registrar_modulo(m)
      manifiestos[[id]] <- m
      publicar("modulo_cargado", list(modulo_id = id, version = m$version), modulo_id = "sistema")

    }, error = function(e) {
      log_error(sprintf("Error cargando módulo '%s': %s", id, e$message))
      errores[[id]] <<- e$message
      publicar("modulo_error", list(modulo_id = id, error = e$message), modulo_id = "sistema")
    })
  }

  if (length(errores) > 0) {
    log_warn(sprintf("Módulos con error: %s", paste(names(errores), collapse = ", ")))
  }

  log_info(sprintf("Módulos cargados: %d/%d", length(manifiestos), length(ids)))
  manifiestos
}

#' Cargar UI de un módulo
cargar_ui_modulo <- function(manifiesto) {
  ui_path <- file.path(manifiesto$.ruta, "ui.R")
  if (!file.exists(ui_path)) {
    return(function(id) tags$div("Módulo sin UI"))
  }
  env <- new.env(parent = globalenv())
  source(ui_path, local = env)
  if (exists("ui", envir = env)) {
    get("ui", envir = env)
  } else {
    function(id) tags$div(sprintf("Módulo '%s' sin función ui()", manifiesto$id))
  }
}

#' Cargar server de un módulo
cargar_server_modulo <- function(manifiesto) {
  server_path <- file.path(manifiesto$.ruta, "server.R")
  if (!file.exists(server_path)) {
    return(function(id, ...) NULL)
  }
  env <- new.env(parent = globalenv())
  source(server_path, local = env)
  if (exists("server", envir = env)) {
    get("server", envir = env)
  } else {
    function(id, ...) NULL
  }
}

#' Cargar motores, análisis y generadores de un módulo
cargar_motores_modulo <- function(manifiesto) {
  for (carpeta in c("motores", "motor", "generacion", "analisis")) {
    dir <- file.path(manifiesto$.ruta, carpeta)
    if (!dir.exists(dir)) next
    archivos <- list.files(dir, pattern = "\\.R$", full.names = TRUE)
    for (f in archivos) {
      tryCatch({
        source(f, local = globalenv())
      }, error = function(e) {
        log_error(sprintf("Error cargando script de módulo %s: %s", f, e$message))
      })
    }
  }
  invisible(TRUE)
}

#' Cargar visualizaciones de un módulo (carpeta visualizaciones/)
cargar_visualizaciones_modulo <- function(manifiesto) {
  viz_dir <- file.path(manifiesto$.ruta, "visualizaciones")
  if (!dir.exists(viz_dir)) return(invisible(NULL))
  archivos <- list.files(viz_dir, pattern = "\\.R$", full.names = TRUE)
  for (f in archivos) {
    tryCatch({
      source(f, local = globalenv())
    }, error = function(e) {
      log_error(sprintf("Error cargando visualización %s: %s", f, e$message))
    })
  }
  invisible(TRUE)
}

#' Cargar ejercicios de un módulo (carpeta ejercicios/)
cargar_ejercicios_modulo <- function(manifiesto) {
  ej_dir <- file.path(manifiesto$.ruta, "ejercicios")
  if (!dir.exists(ej_dir)) return(invisible(NULL))
  archivos <- list.files(ej_dir, pattern = "\\.R$", full.names = TRUE)
  for (f in archivos) {
    tryCatch({
      source(f, local = globalenv())
    }, error = function(e) {
      log_error(sprintf("Error cargando ejercicio %s: %s", f, e$message))
    })
  }
  invisible(TRUE)
}

#' Cargar catálogo de un módulo (carpeta catalogo/)
cargar_catalogo_modulo <- function(manifiesto) {
  cat_dir <- file.path(manifiesto$.ruta, "catalogo")
  if (!dir.exists(cat_dir)) return(invisible(NULL))
  archivos <- list.files(cat_dir, pattern = "\\.R$", full.names = TRUE)
  for (f in archivos) {
    tryCatch({
      source(f, local = globalenv())
    }, error = function(e) {
      log_error(sprintf("Error cargando catálogo %s: %s", f, e$message))
    })
  }
  invisible(TRUE)
}