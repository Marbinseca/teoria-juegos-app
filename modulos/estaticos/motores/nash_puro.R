# =============================================================================
# nash_puro.R
# Cálculo de equilibrios de Nash en estrategias puras por búsqueda exhaustiva.
# =============================================================================

#' Verificar si un perfil es equilibrio de Nash puro
#' @param juego JuegoEstatico
#' @param perfil integer vector (índices de estrategias)
#' @return logical
es_nash_puro <- function(juego, perfil) {
  n_jugadores <- length(juego$jugadores)

  for (i in seq_len(n_jugadores)) {
    pagos_actuales <- obtener_pago(juego, perfil, i)
    estrategias_i <- seq_along(juego$estrategias[[juego$jugadores[i]]])

    for (alt in estrategias_i) {
      if (alt == perfil[i]) next
      perfil_alt <- perfil
      perfil_alt[i] <- alt
      pago_alt <- obtener_pago(juego, perfil_alt, i)
      if (pago_alt > pagos_actuales) {
        return(FALSE)
      }
    }
  }
  TRUE
}

#' Obtener el pago de un jugador en un perfil
#' @param juego JuegoEstatico
#' @param perfil integer vector (índices de estrategias)
#' @param jugador integer índice del jugador (1-based)
#' @return numeric
obtener_pago <- function(juego, perfil, jugador) {
  pagos <- juego$pagos

  # Caso 1: lista de matrices/arrays (uno por jugador) -> formato estándar de la app
  if (is.list(pagos) && !is.data.frame(pagos)) {
    if (length(pagos) < jugador) {
      stop(sprintf("No hay pagos para el jugador %d", jugador))
    }
    P <- pagos[[jugador]]
    if (is.matrix(P)) {
      if (length(perfil) == 2) {
        return(P[perfil[1], perfil[2]])
      } else {
        stop("Matriz de pagos solo soporta 2 jugadores")
      }
    } else if (is.array(P)) {
      indices <- as.list(perfil)
      return(do.call(`[`, c(list(P), indices)))
    }
    stop("Estructura de pagos no soportada en lista")
  }

  # Caso 2: matriz única (para juegos 2x2 donde se asume pago del J1 o simétrico)
  if (is.matrix(pagos)) {
    if (length(perfil) == 2) {
      return(pagos[perfil[1], perfil[2]])
    }
    stop("Matriz única solo soporta 2 jugadores")
  }

  # Caso 3: array n-dimensional con dimensión extra para jugador
  if (is.array(pagos)) {
    dims <- dim(pagos)
    if (length(dims) == length(perfil) + 1) {
      indices <- c(as.list(perfil), list(jugador))
      return(do.call(`[`, c(list(pagos), indices)))
    } else if (length(dims) == length(perfil)) {
      # Array sin dimensión de jugador: se asume pago único
      indices <- as.list(perfil)
      return(do.call(`[`, c(list(pagos), indices)))
    }
  }

  stop("Estructura de pagos no soportada")
}

#' Encontrar todos los equilibrios de Nash puros
#' @param juego JuegoEstatico
#' @return lista de perfiles (integer vectors)
nash_puro <- function(juego) {
  n_jugadores <- length(juego$jugadores)
  n_estrategias <- sapply(juego$jugadores, function(j) length(juego$estrategias[[j]]))

  # Generar todas las combinaciones de perfiles
  grid <- expand.grid(lapply(n_estrategias, function(n) seq_len(n)))
  equilibrios <- list()

  for (k in seq_len(nrow(grid))) {
    perfil <- as.integer(grid[k, ])
    if (es_nash_puro(juego, perfil)) {
      equilibrios[[length(equilibrios) + 1]] <- list(
        perfil = perfil,
        etiquetas = sapply(seq_len(n_jugadores), function(i) {
          juego$estrategias[[juego$jugadores[i]]][perfil[i]]
        }),
        pagos = sapply(seq_len(n_jugadores), function(i) {
          obtener_pago(juego, perfil, i)
        })
      )
    }
  }

  equilibrios
}

#' Resumen de equilibrios puros
resumen_nash_puro <- function(juego) {
  eqs <- nash_puro(juego)
  list(
    n_equilibrios = length(eqs),
    equilibrios = eqs,
    hay_equilibrio = length(eqs) > 0,
    es_unico = length(eqs) == 1
  )
}