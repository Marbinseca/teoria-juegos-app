# =============================================================================
# moran.R
# Proceso de Moran completo: simulación estocástica y probabilidad de fijación.
# =============================================================================

#' Simular proceso de Moran con dos estrategias
#' @param A matrix de pagos (2x2 para simplicidad)
#' @param N tamaño de población
#' @param i_inicial número de individuos de la estrategia 1 al inicio
#' @param pasos número de pasos de simulación
#' @param fitness_1 función de fitness de la estrategia 1 (default: lineal)
#' @param fitness_2 función de fitness de la estrategia 2
#' @return list con trayectoria y estado final
simular_moran <- function(A, N = 100, i_inicial = 1, pasos = 10000,
                           fitness_1 = NULL, fitness_2 = NULL) {
  # Fitness: en el modelo de Moran clásico, el fitness de un individuo
  # de tipo 1 es f1 = 1 - w + w * (pago esperado)
  # Simplificación: usar el pago esperado como fitness directamente

  if (is.null(fitness_1)) {
    fitness_1 <- function(i, N, A) {
      # Pago esperado de la estrategia 1 cuando hay i individuos de tipo 1
      p <- i / N
      A[1, 1] * p + A[1, 2] * (1 - p)
    }
  }
  if (is.null(fitness_2)) {
    fitness_2 <- function(i, N, A) {
      p <- i / N
      A[2, 1] * p + A[2, 2] * (1 - p)
    }
  }

  i <- i_inicial
  trayectoria <- numeric(pasos)
  trayectoria[1] <- i

  for (t in 2:pasos) {
    if (i == 0 || i == N) {
      trayectoria[t:pasos] <- i
      break
    }
    f1 <- max(fitness_1(i, N, A), 0)
    f2 <- max(fitness_2(i, N, A), 0)

    # Probabilidad de que el tipo 1 sea elegido para reproducirse
    prob_repro_1 <- (i * f1) / (i * f1 + (N - i) * f2)

    # Probabilidad de que el tipo 1 sea elegido para morir
    prob_muerte_1 <- i / N

    # Transiciones:
    # i -> i+1: tipo 1 se reproduce y tipo 2 muere
    # i -> i-1: tipo 2 se reproduce y tipo 1 muere
    p_up <- prob_repro_1 * (1 - prob_muerte_1)
    p_down <- (1 - prob_repro_1) * prob_muerte_1

    u <- runif(1)
    if (u < p_up) {
      i <- i + 1
    } else if (u < p_up + p_down) {
      i <- i - 1
    }
    trayectoria[t] <- i
  }

  list(
    trayectoria = trayectoria,
    estado_final = i,
    fijado = (i == N),
    extinto = (i == 0)
  )
}

#' Calcular probabilidad de fijación (fórmula de Kimura o simulación)
#' @param A matrix de pagos
#' @param N tamaño de población
#' @param i_inicial número inicial de individuos de tipo 1
#' @param n_simulaciones número de simulaciones
#' @return probabilidad de fijación estimada
probabilidad_fijacion <- function(A, N = 100, i_inicial = 1, n_simulaciones = 1000) {
  fijados <- 0
  for (s in seq_len(n_simulaciones)) {
    res <- simular_moran(A, N = N, i_inicial = i_inicial, pasos = 10000)
    if (res$fijado) fijados <- fijados + 1
  }
  fijados / n_simulaciones
}

#' Simular proceso de Moran con múltiples estrategias
#' @param A matrix de pagos (n x n)
#' @param N tamaño de población
#' @param frecuencias_iniciales vector de frecuencias iniciales
#' @param pasos número de pasos
#' @return list con trayectoria
simular_moran_multiestrategia <- function(A, N = 100, frecuencias_iniciales,
                                           pasos = 10000) {
  n <- nrow(A)
  # Convertir frecuencias a conteos
  conteos <- round(frecuencias_iniciales * N)
  conteos[1] <- conteos[1] + (N - sum(conteos))  # ajustar

  trayectoria <- matrix(0, nrow = pasos, ncol = n)
  trayectoria[1, ] <- conteos

  for (t in 2:pasos) {
    # Fitness de cada tipo
    frec <- conteos / N
    fitness <- as.vector(A %*% frec)
    fitness <- pmax(fitness, 0)

    # Probabilidad de reproducción de cada tipo
    prob_repro <- (conteos * fitness) / sum(conteos * fitness)
    # Probabilidad de muerte de cada tipo
    prob_muerte <- conteos / N

    # Elegir tipo que se reproduce y tipo que muere
    tipo_repro <- sample(seq_len(n), 1, prob = prob_repro)
    tipo_muerte <- sample(seq_len(n), 1, prob = prob_muerte)

    if (tipo_repro != tipo_muerte) {
      conteos[tipo_repro] <- conteos[tipo_repro] + 1
      conteos[tipo_muerte] <- conteos[tipo_muerte] - 1
    }

    trayectoria[t, ] <- conteos

    # Si una estrategia se fija, parar
    if (max(conteos) == N) {
      trayectoria[t:pasos, ] <- matrix(conteos, nrow = pasos - t + 1, ncol = n, byrow = TRUE)
      break
    }
  }

  list(
    trayectoria = trayectoria,
    frecuencias_finales = conteos / N,
    estado_final = conteos
  )
}