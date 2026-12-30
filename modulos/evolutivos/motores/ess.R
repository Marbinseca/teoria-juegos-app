# =============================================================================
# ess.R
# Estabilidad Evolutiva (ESS) según Maynard Smith.
# =============================================================================

#' Verificar si una estrategia pura es ESS
#' @param A matrix de pagos simétrica
#' @param i índice de la estrategia (1-based)
#' @return logical
es_ess_pura <- function(A, i) {
  n <- nrow(A)
  for (j in seq_len(n)) {
    if (j == i) next
    # Condición 1: u(i, i) >= u(j, i)
    u_ii <- A[i, i]
    u_ji <- A[j, i]
    if (u_ii < u_ji - 1e-10) return(FALSE)
    # Condición 2: si u(i,i) == u(j,i), entonces u(i,j) > u(j,j)
    if (abs(u_ii - u_ji) < 1e-10) {
      if (A[i, j] <= A[j, j] + 1e-10) return(FALSE)
    }
  }
  TRUE
}

#' Verificar si una estrategia mixta es ESS
#' @param A matrix de pagos
#' @param x vector de frecuencias (estrategia mixta)
#' @return logical
es_ess_mixta <- function(A, x) {
  n <- nrow(A)
  # Para estrategia mixta x:
  # 1. u(x, x) >= u(y, x) para todo y
  # 2. Si u(x, x) == u(y, x), entonces u(x, y) > u(y, y)
  u_xx <- as.numeric(t(x) %*% A %*% x)

  # Verificar condición 1 contra estrategias puras
  for (i in seq_len(n)) {
    e_i <- rep(0, n); e_i[i] <- 1
    u_ei_x <- as.numeric(t(e_i) %*% A %*% x)
    if (u_xx < u_ei_x - 1e-10) return(FALSE)
  }

  # Verificar condición 2 contra estrategias puras
  for (i in seq_len(n)) {
    e_i <- rep(0, n); e_i[i] <- 1
    u_ei_x <- as.numeric(t(e_i) %*% A %*% x)
    if (abs(u_xx - u_ei_x) < 1e-10) {
      u_x_ei <- as.numeric(t(x) %*% A %*% e_i)
      u_ei_ei <- A[i, i]
      if (u_x_ei <= u_ei_ei + 1e-10) return(FALSE)
    }
  }
  TRUE
}

#' Encontrar todas las ESS de un juego simétrico
#' @param A matrix de pagos
#' @return list con ESS puras y mixtas
encontrar_ess <- function(A) {
  n <- nrow(A)

  # ESS puras
  ess_puras <- list()
  for (i in seq_len(n)) {
    if (es_ess_pura(A, i)) {
      e <- rep(0, n); e[i] <- 1
      ess_puras[[length(ess_puras) + 1]] <- list(
        tipo = "pura",
        estrategia = i,
        x = e
      )
    }
  }

  # ESS mixtas (solo para 2x2 por ahora)
  ess_mixtas <- list()
  if (n == 2) {
    denom <- A[1,1] - A[1,2] - A[2,1] + A[2,2]
    if (abs(denom) > 1e-10) {
      p <- (A[2,2] - A[2,1]) / denom
      if (p > 0 && p < 1) {
        x <- c(p, 1 - p)
        if (es_ess_mixta(A, x)) {
          ess_mixtas[[1]] <- list(tipo = "mixta", x = x)
        }
      }
    }
  }

  list(
    n_ess = length(ess_puras) + length(ess_mixtas),
    ess_puras = ess_puras,
    ess_mixtas = ess_mixtas
  )
}