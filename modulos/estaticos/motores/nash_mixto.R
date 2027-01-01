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

  # Para n x m: enumerar todos los soportes posibles y resolver cada uno.
  # Esta enumeración incluye equilibrios de soporte parcial y evita el sesgo
  # que introduce asumir que todas las estrategias tienen probabilidad positiva.
  if (!requireNamespace("nleqslv", quietly = TRUE)) {
    stop("Paquete 'nleqslv' requerido. Instala con install.packages('nleqslv')")
  }

  combinaciones_subconjunto <- function(tamano) {
    indices <- seq_len(tamano)
    out <- list()
    for (k in seq_len(tamano)) {
      out <- c(out, combn(indices, k, simplify = FALSE))
    }
    out
  }

  equilibrios <- list()
  soportes_p <- combinaciones_subconjunto(n)
  soportes_q <- combinaciones_subconjunto(m)

  for (soporte_p in soportes_p) {
    for (soporte_q in soportes_q) {
      r <- length(soporte_p)
      s <- length(soporte_q)
      nvars <- (r - 1) + (s - 1)

      if (nvars == 0) {
        p_apoyo <- rep(0, n)
        q_apoyo <- rep(0, m)
        p_apoyo[soporte_p] <- 1
        q_apoyo[soporte_q] <- 1
        p <- p_apoyo
        q <- q_apoyo
      } else {
        residuos <- function(x) {
          p_apoyo <- rep(0, n)
          q_apoyo <- rep(0, m)
          if (r > 1) {
            p_libres <- x[seq_len(r - 1)]
            p_apoyo[soporte_p] <- c(p_libres, 1 - sum(p_libres))
          } else {
            p_apoyo[soporte_p] <- 1
          }
          offset <- r - 1
          if (s > 1) {
            q_libres <- x[offset + seq_len(s - 1)]
            q_apoyo[soporte_q] <- c(q_libres, 1 - sum(q_libres))
          } else {
            q_apoyo[soporte_q] <- 1
          }
          eq <- numeric(nvars)
          idx <- 1
          if (r > 1) {
            v_j1 <- sum(A[soporte_p[1], soporte_q] * q_apoyo[soporte_q])
            for (i in soporte_p[-1]) {
              eq[idx] <- sum(A[i, soporte_q] * q_apoyo[soporte_q]) - v_j1
              idx <- idx + 1
            }
          }
          if (s > 1) {
            v_j2 <- sum(p_apoyo[soporte_p] * B[soporte_p, soporte_q[1]])
            for (j in soporte_q[-1]) {
              eq[idx] <- sum(p_apoyo[soporte_p] * B[soporte_p, j]) - v_j2
              idx <- idx + 1
            }
          }
          eq
        }

        x0 <- rep(1 / max(2, nvars + 1), nvars)
        sol <- tryCatch(
          nleqslv::nleqslv(x0, residuos, control = list(maxit = 500)),
          error = function(e) NULL
        )
        if (is.null(sol) || !sol$termcd %in% c(1, 2)) next

        p <- rep(0, n)
        q <- rep(0, m)
        if (r > 1) {
          p_libres <- sol$x[seq_len(r - 1)]
          p[soporte_p] <- c(p_libres, 1 - sum(p_libres))
        } else {
          p[soporte_p] <- 1
        }
        offset <- r - 1
        if (s > 1) {
          q_libres <- sol$x[offset + seq_len(s - 1)]
          q[soporte_q] <- c(q_libres, 1 - sum(q_libres))
        } else {
          q[soporte_q] <- 1
        }
      }

      if (any(p < -tolerancia) || any(q < -tolerancia)) next
      p[p < 0 & p >= -tolerancia] <- 0
      q[q < 0 & q >= -tolerancia] <- 0
      if (abs(sum(p) - 1) > tolerancia || abs(sum(q) - 1) > tolerancia) next
      p <- p / sum(p)
      q <- q / sum(q)

      pagos_j1 <- as.vector(A %*% q)
      pagos_j2 <- as.vector(t(B) %*% p)
      pago_mejor_j1 <- max(pagos_j1)
      pago_mejor_j2 <- max(pagos_j2)
      pago_p <- sum(p * pagos_j1)
      pago_q <- sum(pagos_j2 * q)
      if (pago_mejor_j1 - pago_p <= tolerancia &&
          pago_mejor_j2 - pago_q <= tolerancia) {
        equilibrios[[length(equilibrios) + 1]] <- list(
          sigma_j1 = p,
          sigma_j2 = q,
          pagos_esperados = c(pago_p, pago_q),
          soporte_j1 = which(p > tolerancia),
          soporte_j2 = which(q > tolerancia)
        )
      }
    }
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