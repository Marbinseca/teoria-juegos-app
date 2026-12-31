# =============================================================================
# comparacion_escenarios.R
# Comparación de escenarios (conjuntos de parámetros) lado a lado.
# =============================================================================

#' Definir un escenario
#' @param nombre character
#' @param parametros list (ej. list(delta = 0.9, mutacion = 0.01))
#' @param descripcion character
nuevo_escenario <- function(nombre, parametros, descripcion = "") {
  list(
    nombre = nombre,
    parametros = parametros,
    descripcion = descripcion
  )
}

#' Evaluar un escenario sobre un juego
#' @param juego_base JuegoEstatico
#' @param escenario list
#' @return list con resultados
evaluar_escenario <- function(juego_base, escenario) {
  p <- escenario$parametros
  resultado <- list(nombre = escenario$nombre, parametros = p)

  # Calcular equilibrios del juego base
  tryCatch({
    np <- nash_puro(juego_base)
    nm <- nash_mixto(juego_base, max_intentos = 20)
    resultado$n_nash_puro <- length(np)
    resultado$n_nash_mixto <- length(nm)
    resultado$nash_puro_principal <- if (length(np) > 0) np[[1]]$etiquetas else NULL
    resultado$nash_mixto_principal <- if (length(nm) > 0) nm[[1]] else NULL
  }, error = function(e) {
    resultado$error <- e$message
  })

  # Si hay delta, evaluar Folk
  if (!is.null(p$delta)) {
    tryCatch({
      folk <- folk_theorem(juego_base, delta = p$delta)
      resultado$n_vertices_sostenibles <- folk$n_vertices_sostenibles
      resultado$minmax <- folk$minmax
    }, error = function(e) NULL)
  }

  resultado
}

#' Comparar múltiples escenarios
#' @param juego_base JuegoEstatico
#' @param escenarios list de escenarios
#' @return data.frame comparativo
comparar_escenarios <- function(juego_base, escenarios) {
  resultados <- lapply(escenarios, function(e) evaluar_escenario(juego_base, e))

  df <- data.frame(
    Escenario = vapply(resultados, function(r) r$nombre, character(1)),
    Nash_puros = vapply(resultados, function(r) {
      if (is.null(r$n_nash_puro)) NA_integer_ else r$n_nash_puro
    }, integer(1)),
    Nash_mixtos = vapply(resultados, function(r) {
      if (is.null(r$n_nash_mixto)) NA_integer_ else r$n_nash_mixto
    }, integer(1)),
    stringsAsFactors = FALSE
  )

  if (any(!is.na(vapply(resultados, function(r) r$n_vertices_sostenibles, numeric(1))))) {
    df$Vertices_sostenibles <- vapply(resultados, function(r) {
      if (is.null(r$n_vertices_sostenibles)) NA_integer_ else r$n_vertices_sostenibles
    }, integer(1))
  }

  df
}

#' Generar escenarios paramétricos (grid)
#' @param nombre_base character
#' @param grid list nombrada: grid$delta = c(0.5, 0.7, 0.9)
#' @return list de escenarios
generar_escenarios_grid <- function(nombre_base = "Escenario", grid = list()) {
  if (length(grid) == 0) return(list())

  # Generar todas las combinaciones
  combos <- expand.grid(grid, stringsAsFactors = FALSE)
  escenarios <- list()
  for (i in seq_len(nrow(combos))) {
    p <- as.list(combos[i, ])
    nombre <- paste0(nombre_base, "_", i, " (",
                     paste(names(p), p, sep = "=", collapse = ", "), ")")
    escenarios[[i]] <- nuevo_escenario(nombre, p)
  }
  escenarios
}