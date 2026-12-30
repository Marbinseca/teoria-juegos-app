# =============================================================================
# nash_mixto.R
# Cálculo de equilibrios de Nash en estrategias mixtas.
# Para 2x2: fórmula analítica. Para n x m: solver numérico con soporte.
# =============================================================================

#' Nash mixto para juego 2x2 (fórmula analítica)
#' @param juego JuegoEstatico 2x2
#' @return list con estrategias mixtas de equilibrio y pagos esperados
nash_mixto_2x2 <- function(juego) {
  if (length(juego$jugadores) != 2) {
    stop("nash_mixto_2x2 requiere exactamente 2 jugadores")
  }
  A <- juego$pagos[[1]]  # Matriz de pagos J1
  B <- juego$pagos[[2]]  # Matriz de pagos J2

  # Estrategia mixta de J1 (p sobre filas)
  # p A[,1] + (1-p) A[,2] = p A[,1] + (1-p) A[,2]
  denom_p <- A[1,1] - A[1,2] - A[2,1] + A[2,2]
  if (abs(denom_p) < 1e-12) {
    return(list(existe = FALSE, motivo = "Matriz de pagos J1 degenerada"))
  }
  p <- (A[2,2] - A[2,1]) / denom_p

  # Estrategia mixta de J2 (q sobre columnas)
  denom_q <- B[1,1] - B[2,1] - B[1,2] + B[2,2]
  if (abs(denom_q) < 1e-12) {
    return(list(existe = FALSE, motivo = "Matriz de pagos J2 degenerada"))
  }
  q <- (B[2,2] - B[1,2]) / denom_q

  if (p < 0 || p > 1 || q < 0 || q > 1) {
    return(list(existe = FALSE, motivo = "Estrategia mixta fuera de [0,1]"))
  }

  # Pagos esperados
  pago_j1 <- p * q * A[1,1] + p * (1-q) * A[1,2] +
             (1-p) * q * A[2,1] + (1-p) * (1-q) * A[2,2]
  pago_j2 <- p * q * B[1,1] + p * (1-q) * B[1,2] +
             (1-p) * q * B[2,1] + (1-p) * (1-q) * B[2,2]

  list(
    existe = TRUE,
    p = p,
    q = q,
    sigma_j1 = c(p, 1-p),
    sigma_j2 = c(q, 1-q),
    pagos_esperados = c(pago_j1, pago_j2)
  )
}

#' Nash mixto general para n x m (solver numérico)
#' @param juego JuegoEstatico con 2 jugadores
#' @param tolerancia numeric
#' @param max_intentos integer
#' @return lista con equilibrios mixtos encontrados
nash_mixto_general <- function(juego, tolerancia = 1e-6, max_intentos = 100) {
  if (length(juego$jugadores) != 2) {
    stop("nash_mixto_general solo soporta 2 jugadores por ahora")
  }

  A <- juego$pagos[[1]]
  B <- juego$pagos[[2]]
  n <- nrow(A)
  m <- ncol(A)

  # Para 2x2 usar fórmula analítica
  if (n == 2 && m == 2) {
    return(list(nash_mixto_2x2(juego)))
  }

  # Para n x m: buscar equilibrios con soporte completo
  # Usamos nleqslv para resolver el sistema de indiferencia
  if (!requireNamespace("nleqslv", quietly = TRUE)) {
    stop("Paquete 'nleqslv' requerido. Instala con install.packages('nleqslv')")
  }

  # Sistema: J1 indiferente entre todas sus estrategias en el soporte de J2
  # J2 indiferente entre todas sus estrategias en el soporte de J1
  # Incógnitas: p (n-1 libres), q (m-1 libres), v1, v2 (valores)
  # Ecuaciones: A %*% q = v1 * 1_n, B^T %*% p = v2 * 1_m

  # Función de residuos
  residuos <- function(x) {
    p <- c(x[1:(n-1)], 1 - sum(x[1:(n-1)]))
    q <- c(x[n:(n+m-2)], 1 - sum(x[n:(n+m-2)]))
    v1 <- x[n+m-1]
    v2 <- x[n+m]

    eq1 <- as.vector(A %*% q) - v1
    eq2 <- as.vector(t(B) %*% p) - v2
    c(eq1, eq2)
  }

  # Múltiples puntos de partida
  equilibrios <- list()
  for (intento in seq_len(max_intentos)) {
    x0 <- runif(n + m, 0, 1)
    x0 <- x0 / sum(x0)  # normalizar
    tryCatch({
      sol <- nleqslv::nleqslv(x0, residuos, control = list(maxit = 500))
      if (sol$termcd %in% c(1, 2)) {
        p <- c(sol$x[1:(n-1)], 1 - sum(sol$x[1:(n-1)]))
        q <- c(sol$x[n:(n+m-2)], 1 - sum(sol$x[n:(n+m-2)]))
        if (all(p >= -tolerancia) && all(q >= -tolerancia)) {
          # Normalizar y verificar
          p <- pmax(p, 0); p <- p / sum(p)
          q <- pmax(q, 0); q <- q / sum(q)
          equilibrios[[length(equilibrios) + 1]] <- list(
            sigma_j1 = p,
            sigma_j2 = q,
            pagos_esperados = c(sum(p * (A %*% q)), sum(q * (t(B) %*% p)))
          )
        }
      }
    }, error = function(e) NULL)
  }

  # Eliminar duplicados
  if (length(equilibrios) > 1) {
    equilibrios <- eliminar_duplicados_mixtos(equilibrios, tolerancia)
  }

  equilibrios
}

#' Eliminar equilibrios mixtos duplicados
eliminar_duplicados_mixtos <- function(equilibrios, tol = 1e-4) {
  mantener <- logical(length(equilibrios))
  mantener[1] <- TRUE
  for (i in 2:length(equilibrios)) {
    duplicado <- FALSE
    for (j in which(mantener)) {
      if (length(equilibrios[[i]]$sigma_j1) == length(equilibrios[[j]]$sigma_j1) &&
          all(abs(equilibrios[[i]]$sigma_j1 - equilibrios[[j]]$sigma_j1) < tol) &&
          all(abs(equilibrios[[i]]$sigma_j2 - equilibrios[[j]]$sigma_j2) < tol)) {
        duplicado <- TRUE
        break
      }
    }
    mantener[i] <- !duplicado
  }
  equilibrios[mantener]
}

#' Nash mixto (dispatcher)
nash_mixto <- function(juego, ...) {
  n <- length(juego$estrategias[[juego$jugadores[1]]])
  m <- length(juego$estrategias[[juego$jugadores[2]]])
  if (n == 2 && m == 2) {
    res <- nash_mixto_2x2(juego)
    if (res$existe) return(list(res)) else return(list())
  }
  nash_mixto_general(juego, ...)
}