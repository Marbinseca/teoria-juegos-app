# =============================================================================
# minimax.R
# Valor minimax para juegos de suma cero (programación lineal).
# =============================================================================

#' Valor minimax para juego de suma cero 2x2 (fórmula analítica)
minimax_2x2 <- function(A) {
  # A: matriz de pagos para J1 (J2 minimiza)
  a <- A[1,1]; b <- A[1,2]; c <- A[2,1]; d <- A[2,2]
  denom <- a + d - b - c
  if (abs(denom) < 1e-12) {
    # Juego con estrategia pura dominante
    return(list(
      valor = min(max(a, c), max(b, d)),
      estrategia_j1 = if (max(a, c) >= max(b, d)) c(1, 0) else c(0, 1),
      estrategia_j2 = if (min(a, b) <= min(c, d)) c(1, 0) else c(0, 1)
    ))
  }
  p <- (d - c) / denom
  q <- (d - b) / denom
  valor <- (a*d - b*c) / denom
  list(
    valor = valor,
    estrategia_j1 = c(p, 1-p),
    estrategia_j2 = c(q, 1-q)
  )
}

#' Valor minimax general (programación lineal)
minimax_lp <- function(A) {
  if (!requireNamespace("lpSolve", quietly = TRUE)) {
    stop("Paquete 'lpSolve' requerido. Instala con install.packages('lpSolve')")
  }

  n <- nrow(A)
  m <- ncol(A)

  # Maximizar v sujeto a: A^T p >= v * 1_m, sum(p) = 1, p >= 0
  # Reformular: maximizar v
  # Variables: p_1..p_n, v
  # Restricciones: -A^T p + v * 1_m <= 0, sum(p) = 1

  f.obj <- c(rep(0, n), 1)  # Maximizar v
  f.con <- rbind(
    cbind(-t(A), rep(1, m)),  # -A^T p + v <= 0
    c(rep(1, n), 0)           # sum(p) = 1
  )
  f.dir <- c(rep("<=", m), "=")
  f.rhs <- c(rep(0, m), 1)

  sol <- lpSolve::lp("max", f.obj, f.con, f.dir, f.rhs)

  if (sol$status != 0) {
    stop("Solver LP falló para minimax")
  }

  p <- sol$solution[1:n]
  v <- sol$solution[n + 1]

  # Estrategia de J2 (dual)
  f.obj2 <- c(rep(0, m), -1)  # Minimizar -w
  f.con2 <- rbind(
    cbind(A, rep(-1, n)),     # A q - w <= 0
    c(rep(1, m), 0)           # sum(q) = 1
  )
  f.dir2 <- c(rep("<=", n), "=")
  f.rhs2 <- c(rep(0, n), 1)

  sol2 <- lpSolve::lp("max", f.obj2, f.con2, f.dir2, f.rhs2)
  q <- sol2$solution[1:m]

  list(
    valor = v,
    estrategia_j1 = p,
    estrategia_j2 = q
  )
}

#' Minimax (dispatcher)
minimax <- function(juego) {
  if (length(juego$jugadores) != 2) {
    stop("minimax solo soporta 2 jugadores")
  }
  A <- juego$pagos[[1]]
  if (nrow(A) == 2 && ncol(A) == 2) {
    return(minimax_2x2(A))
  }
  minimax_lp(A)
}

#' Verificar si el juego es de suma cero
es_suma_cero <- function(juego) {
  if (length(juego$jugadores) != 2) return(FALSE)
  A <- juego$pagos[[1]]
  B <- juego$pagos[[2]]
  all(abs(A + B) < 1e-10)
}