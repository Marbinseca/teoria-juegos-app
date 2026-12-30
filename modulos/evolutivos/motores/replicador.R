# =============================================================================
# replicador.R
# Dinámica de replicador determinista.
# =============================================================================

#' Dinámica de replicador (ODE)
#' @param juego_evolutivo JuegoEvolutivo
#' @param t_max tiempo máximo de simulación
#' @param n_puntos número de puntos de evaluación
#' @return list con trayectoria y estado final
dinamica_replicador <- function(juego_evolutivo, t_max = 50, n_puntos = 500) {
  if (!requireNamespace("deSolve", quietly = TRUE)) {
    stop("Paquete 'deSolve' requerido. Instala con install.packages('deSolve')")
  }

  A <- matriz_pagos_evolutiva(juego_evolutivo$juego_base)
  n <- nrow(A)
  x0 <- unlist(juego_evolutivo$poblacion_inicial)
  if (length(x0) != n) {
    stop("poblacion_inicial debe tener una frecuencia por estrategia")
  }
  x0 <- x0 / sum(x0)

  # Función de fitness: f(x) = A %*% x
  # Replicador: dx_i/dt = x_i * (f_i(x) - f_bar(x))
  # f_bar(x) = x^T A x
  derivada <- function(t, x, parms) {
    f <- as.vector(A %*% x)
    f_bar <- sum(x * f)
    dx <- x * (f - f_bar)
    list(dx)
  }

  tiempos <- seq(0, t_max, length.out = n_puntos)
  sol <- deSolve::ode(y = x0, times = tiempos, func = derivada, parms = NULL)

  # Convertir a data.frame
  df <- as.data.frame(sol)
  names(df)[1] <- "t"
  names(df)[-1] <- names(juego_evolutivo$poblacion_inicial)

  list(
    trayectoria = df,
    estado_final = as.numeric(sol[nrow(sol), -1]),
    tiempos = tiempos,
    matriz_pagos = A
  )
}

#' Encontrar puntos fijos de la dinámica de replicador
#' @param A matrix de pagos
#' @return list con puntos fijos (puros y mixtos)
puntos_fijos_replicador <- function(A) {
  n <- nrow(A)
  puntos_fijos <- list()

  # Puntos fijos puros: cada estrategia pura es punto fijo
  for (i in seq_len(n)) {
    e <- rep(0, n); e[i] <- 1
    puntos_fijos[[length(puntos_fijos) + 1]] <- list(
      tipo = "puro",
      estrategia = i,
      x = e
    )
  }

  # Punto fijo interior (si existe): resolver A x = c * 1, sum(x) = 1
  # Para 2x2: x* = (A[2,2] - A[2,1]) / (A[1,1] - A[1,2] - A[2,1] + A[2,2])
  if (n == 2) {
    denom <- A[1,1] - A[1,2] - A[2,1] + A[2,2]
    if (abs(denom) > 1e-10) {
      p <- (A[2,2] - A[2,1]) / denom
      if (p > 0 && p < 1) {
        puntos_fijos[[length(puntos_fijos) + 1]] <- list(
          tipo = "mixto",
          x = c(p, 1 - p)
        )
      }
    }
  }

  puntos_fijos
}

#' Clasificar la estabilidad de un punto fijo (para 2x2)
#' @param A matrix de pagos
#' @param x punto fijo (vector de frecuencias)
#' @return "estable" | "inestable" | "desconocido"
estabilidad_punto_fijo <- function(A, x) {
  if (length(x) != 2) return("desconocido")

  # Para 2x2, analizar el signo de la derivada en el punto fijo
  f <- as.vector(A %*% x)
  f_bar <- sum(x * f)
  # Si f[1] > f_bar, la estrategia 1 crece; si f[1] < f_bar, decrece
  # En el punto fijo, f[1] = f_bar
  # La estabilidad depende de si el punto fijo atrae o repele
  # Aproximación: evaluar en un punto cercano
  eps <- 1e-4
  x_cerca <- c(x[1] + eps, x[2] - eps)
  f_cerca <- as.vector(A %*% x_cerca)
  f_bar_cerca <- sum(x_cerca * f_cerca)
  derivada_1 <- x_cerca[1] * (f_cerca[1] - f_bar_cerca)

  if (derivada_1 < 0) "estable" else if (derivada_1 > 0) "inestable" else "desconocido"
}