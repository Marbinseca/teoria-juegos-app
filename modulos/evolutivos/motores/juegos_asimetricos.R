# =============================================================================
# juegos_asimetricos.R
# Juegos evolutivos asimétricos (Halcón-Paloma generalizado).
# =============================================================================

#' Crear un juego asimétrico (matriz de pagos no simétrica)
#' @param A matrix de pagos para el jugador 1
#' @param B matrix de pagos para el jugador 2
#' @return list con A y B
nuevo_juego_asimetrico <- function(A, B) {
  if (nrow(A) != nrow(B) || ncol(A) != ncol(B)) {
    stop("A y B deben tener las mismas dimensiones")
  }
  list(A = A, B = B)
}

#' Dinámica de replicador para juego asimétrico
#' @param juego_asimetrico list con A y B
#' @param x0 vector de frecuencias iniciales para el jugador 1
#' @param y0 vector de frecuencias iniciales para el jugador 2
#' @param t_max tiempo máximo
#' @param n_puntos número de puntos
#' @return list con trayectoria
replicador_asimetrico <- function(juego_asimetrico, x0, y0, t_max = 50, n_puntos = 500) {
  if (!requireNamespace("deSolve", quietly = TRUE)) {
    stop("Paquete 'deSolve' requerido")
  }

  A <- juego_asimetrico$A
  B <- juego_asimetrico$B
  n1 <- nrow(A)
  n2 <- nrow(B)

  # Sistema: dx/dt = x * (A y - x^T A y), dy/dt = y * (B^T x - y^T B^T x)
  derivada <- function(t, estado, parms) {
    x <- estado[1:n1]
    y <- estado[(n1 + 1):(n1 + n2)]
    f_x <- as.vector(A %*% y)
    f_y <- as.vector(t(B) %*% x)
    f_bar_x <- sum(x * f_x)
    f_bar_y <- sum(y * f_y)
    dx <- x * (f_x - f_bar_x)
    dy <- y * (f_y - f_bar_y)
    list(c(dx, dy))
  }

  estado_inicial <- c(x0, y0)
  tiempos <- seq(0, t_max, length.out = n_puntos)
  sol <- deSolve::ode(y = estado_inicial, times = tiempos, func = derivada, parms = NULL)

  list(
    trayectoria = as.data.frame(sol),
    tiempos = tiempos,
    A = A, B = B
  )
}

#' ESS en juego asimétrico (pares de estrategias)
#' @param juego_asimetrico list con A y B
#' @return list con pares ESS
ess_asimetrico <- function(juego_asimetrico) {
  A <- juego_asimetrico$A
  B <- juego_asimetrico$B
  n1 <- nrow(A); n2 <- ncol(B)

  # Un par (i, j) es ESS asimétrico si:
  # 1. (i, j) es Nash del juego asimétrico
  # 2. Cualquier desviación unilateral no es rentable
  ess <- list()
  for (i in seq_len(n1)) {
    for (j in seq_len(n2)) {
      # Verificar Nash
      es_nash <- TRUE
      for (alt_i in seq_len(n1)) {
        if (alt_i == i) next
        if (A[alt_i, j] > A[i, j] + 1e-10) {
          es_nash <- FALSE; break
        }
      }
      if (es_nash) {
        for (alt_j in seq_len(n2)) {
          if (alt_j == j) next
          if (B[i, alt_j] > B[i, j] + 1e-10) {
            es_nash <- FALSE; break
          }
        }
      }
      if (es_nash) {
        ess[[length(ess) + 1]] <- list(i = i, j = j)
      }
    }
  }

  list(n_ess = length(ess), ess = ess)
}