# =============================================================================
# subastas.R
# Equilibrio bayesiano en subastas de primer y segundo precio.
# =============================================================================

#' Subasta de segundo precio (Vickrey): estrategia dominante
#' @param n_postores integer
#' @param distribucion función que genera valores (e.g. runif)
#' @param n_simulaciones integer
#' @return list con estadísticas
subasta_segundo_precio <- function(n_postores = 2, distribucion = function(n) runif(n, 0, 1),
                                    n_simulaciones = 1000) {
  # En subasta de segundo precio, la estrategia dominante es ofertar el valor.
  # El ganador paga el segundo valor más alto.

  ganancias <- numeric(n_simulaciones)
  for (s in seq_len(n_simulaciones)) {
    valores <- distribucion(n_postores)
    ofertas <- valores  # estrategia dominante
    ganador <- which.max(ofertas)
    segundo <- sort(ofertas, decreasing = TRUE)[2]
    ganancias[s] <- valores[ganador] - segundo
  }

  list(
    ganancia_esperada = mean(ganancias),
    ganancia_sd = sd(ganancias),
    estrategia = "Ofertar el valor (estrategia dominante)"
  )
}

#' Subasta de primer precio: equilibrio simétrico con valores uniformes
#' @param n_postores integer
#' @param n_simulaciones integer
#' @return list con estadísticas
subasta_primer_precio <- function(n_postores = 2, n_simulaciones = 1000) {
  # Para valores uniformes en [0,1], el equilibrio simétrico es:
  # b(v) = (n-1)/n * v

  ganancias <- numeric(n_simulaciones)
  for (s in seq_len(n_simulaciones)) {
    valores <- runif(n_postores, 0, 1)
    ofertas <- (n_postores - 1) / n_postores * valores
    ganador <- which.max(ofertas)
    ganancias[s] <- valores[ganador] - ofertas[ganador]
  }

  list(
    ganancia_esperada = mean(ganancias),
    ganancia_sd = sd(ganancias),
    estrategia = sprintf("b(v) = %g * v", (n_postores - 1) / n_postores)
  )
}

#' Simular subasta de primer precio con estrategia arbitraria
simular_subasta <- function(n_postores, estrategia, distribucion = function(n) runif(n, 0, 1),
                             n_simulaciones = 1000) {
  ganancias <- numeric(n_simulaciones)
  for (s in seq_len(n_simulaciones)) {
    valores <- distribucion(n_postores)
    ofertas <- estrategia(valores)
    ganador <- which.max(ofertas)
    ganancias[s] <- valores[ganador] - ofertas[ganador]
  }
  list(ganancia_esperada = mean(ganancias), ganancia_sd = sd(ganancias))
}