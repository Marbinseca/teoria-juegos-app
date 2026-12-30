# =============================================================================
# mutacion_seleccion.R
# Dinámica de replicador con mutación (equilibrio mutación-selección).
# =============================================================================

#' Dinámica de replicador con mutación
#' @param juego_evolutivo JuegoEvolutivo
#' @param t_max tiempo máximo
#' @param n_puntos número de puntos
#' @return list con trayectoria
dinamica_replicador_mutacion <- function(juego_evolutivo, t_max = 50, n_puntos = 500) {
  if (!requireNamespace("deSolve", quietly = TRUE)) {
    stop("Paquete 'deSolve' requerido")
  }

  A <- matriz_pagos_evolutiva(juego_evolutivo$juego_base)
  n <- nrow(A)
  x0 <- unlist(juego_evolutivo$poblacion_inicial)
  x0 <- x0 / sum(x0)
  mu <- juego_evolutivo$mutacion

  # Matriz de mutación: Q[i,j] = probabilidad de mutar de i a j
  # Simplificación: mutación uniforme (cada estrategia muta a cualquier otra
  # con probabilidad mu/(n-1))
  Q <- matrix(mu / (n - 1), n, n)
  diag(Q) <- 1 - mu

  derivada <- function(t, x, parms) {
    f <- as.vector(A %*% x)
    f_bar <- sum(x * f)
    # Replicador con mutación: dx/dt = x * (f - f_bar) + (Q^T x - x)
    dx <- x * (f - f_bar) + as.vector(t(Q) %*% x - x)
    list(dx)
  }

  tiempos <- seq(0, t_max, length.out = n_puntos)
  sol <- deSolve::ode(y = x0, times = tiempos, func = derivada, parms = NULL)

  df <- as.data.frame(sol)
  names(df)[1] <- "t"
  names(df)[-1] <- names(juego_evolutivo$poblacion_inicial)

  list(
    trayectoria = df,
    estado_final = as.numeric(sol[nrow(sol), -1]),
    tiempos = tiempos
  )
}

#' Encontrar el equilibrio mutación-selección (punto fijo con mutación)
#' @param A matrix de pagos
#' @param mu tasa de mutación
#' @return vector de frecuencias en equilibrio
equilibrio_mutacion_seleccion <- function(A, mu = 0.01) {
  n <- nrow(A)
  # Punto fijo: x * (f - f_bar) + (Q^T x - x) = 0
  # Resolver numéricamente con optimización
  Q <- matrix(mu / (n - 1), n, n)
  diag(Q) <- 1 - mu

  # Función de residuo
  residuo <- function(x) {
    x <- pmax(x, 0); x <- x / sum(x)
    f <- as.vector(A %*% x)
    f_bar <- sum(x * f)
    x * (f - f_bar) + as.vector(t(Q) %*% x - x)
  }

  # Buscar solución con nleqslv
  if (!requireNamespace("nleqslv", quietly = TRUE)) {
    stop("Paquete 'nleqslv' requerido")
  }

  x0 <- rep(1/n, n)
  sol <- nleqslv::nleqslv(x0, residuo, control = list(maxit = 1000))
  x_eq <- pmax(sol$x, 0)
  x_eq / sum(x_eq)
}