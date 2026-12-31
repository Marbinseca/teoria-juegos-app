# =============================================================================
# sensibilidad.R
# Análisis de sensibilidad paramétrica: cómo cambian los equilibrios
# cuando varía un parámetro (ej. delta, pagos, tasa de mutación).
# =============================================================================

#' Análisis de sensibilidad de un juego estático respecto a un pago
#' @param juego_base JuegoEstatico
#' @param indice_jugador integer (1 o 2)
#' @param fila integer (fila de la matriz de pagos)
#' @param col integer (columna de la matriz de pagos)
#' @param valores numeric vector de valores a probar
#' @return data.frame con resultados por valor
sensibilidad_pago <- function(juego_base, indice_jugador, fila, col,
                               valores = seq(-5, 10, by = 0.5),
                               max_intentos_mixtos = 20) {
  resultados <- data.frame(
    valor = valores,
    n_nash_puro = integer(length(valores)),
    n_nash_mixto = integer(length(valores)),
    n_dominadas = integer(length(valores)),
    stringsAsFactors = FALSE
  )

  for (k in seq_along(valores)) {
    juego_mod <- juego_base
    juego_mod$pagos[[indice_jugador]][fila, col] <- valores[k]
    tryCatch({
      np <- nash_puro(juego_mod)
      nm <- nash_mixto(juego_mod, max_intentos = max_intentos_mixtos)
      dom <- eliminacion_iterativa_dominadas(juego_mod, "estricta")
      resultados$n_nash_puro[k] <- length(np)
      resultados$n_nash_mixto[k] <- length(nm)
      resultados$n_dominadas[k] <- dom$n_pasos
    }, error = function(e) {
      resultados$n_nash_puro[k] <- NA
    })
  }
  resultados
}

#' Análisis de sensibilidad de un juego repetido respecto a delta
#' @param juego_base JuegoEstatico
#' @param perfil_coop integer vector
#' @param perfil_castigo integer vector
#' @param deltas numeric vector
#' @return data.frame con delta crítico y sostenibilidad
sensibilidad_delta <- function(juego_base, perfil_coop, perfil_castigo,
                                deltas = seq(0.1, 0.99, by = 0.05)) {
  res_grim <- tryCatch(
    delta_critico_grim(juego_base, perfil_coop, perfil_castigo),
    error = function(e) NULL
  )
  delta_crit <- if (!is.null(res_grim)) res_grim$delta_critico else NA

  data.frame(
    delta = deltas,
    sostenible = if (!is.na(delta_crit)) deltas >= delta_crit else FALSE,
    delta_critico = delta_crit,
    stringsAsFactors = FALSE
  )
}

#' Análisis de sensibilidad de un juego evolutivo respecto a la tasa de mutación
#' @param juego_base JuegoEstatico
#' @param frecuencias_iniciales list
#' @param mutaciones numeric vector
#' @param t_max numeric
#' @return data.frame con estado final por mutación
sensibilidad_mutacion <- function(juego_base, frecuencias_iniciales,
                                   mutaciones = c(0, 0.01, 0.05, 0.1, 0.2),
                                   t_max = 30) {
  resultados <- data.frame()
  for (mu in mutaciones) {
    je <- nuevo_juego_evolutivo_completo(
      juego_base, frecuencias_iniciales, proceso = "replicador", mutacion = mu
    )
    res <- tryCatch(
      dinamica_replicador_mutacion(je, t_max = t_max),
      error = function(e) NULL
    )
    if (!is.null(res)) {
      for (j in seq_along(res$estado_final)) {
        resultados <- rbind(resultados, data.frame(
          mutacion = mu,
          estrategia = j,
          frecuencia_final = res$estado_final[j],
          stringsAsFactors = FALSE
        ))
      }
    }
  }
  resultados
}

#' Sensibilidad del pago de cooperación en juegos repetidos
sensibilidad_pago_cooperacion <- function(juego_base, perfil_coop,
                                           perfiles_castigo = NULL,
                                           deltas = seq(0.1, 0.99, by = 0.05)) {
  if (is.null(perfiles_castigo)) {
    # Usar el peor perfil para cada jugador como castigo
    A <- juego_base$pagos[[1]]; B <- juego_base$pagos[[2]]
    perfiles_castigo <- list(
      c(which(A == min(A), arr.ind = TRUE)[1, 1], which(A == min(A), arr.ind = TRUE)[1, 2]),
      c(which(B == min(B), arr.ind = TRUE)[1, 1], which(B == min(B), arr.ind = TRUE)[1, 2])
    )
  }

  deltas_crit <- sapply(perfiles_castigo, function(pc) {
    tryCatch(delta_critico_grim(juego_base, perfil_coop, pc)$delta_critico,
             error = function(e) NA)
  })

  data.frame(
    delta = deltas,
    sostenible = deltas >= min(deltas_crit, na.rm = TRUE),
    delta_critico_min = min(deltas_crit, na.rm = TRUE),
    stringsAsFactors = FALSE
  )
}