# =============================================================================
# pbe.R
# Perfect Bayesian Equilibrium para juegos de señalización.
# =============================================================================

#' Juego de señalización: representación específica
#' @param tipos character vector (tipos del emisor)
#' @param prior numeric vector (probabilidades previas de cada tipo)
#' @param mensajes character vector (señales posibles)
#' @param acciones_receptor character vector (acciones del receptor)
#' @param pagos_emisor función(tipo, mensaje, accion) -> numeric
#' @param pagos_receptor función(tipo, mensaje, accion) -> numeric
nuevo_juego_senalizacion <- function(tipos, prior, mensajes, acciones_receptor,
                                      pagos_emisor, pagos_receptor) {
  stopifnot(length(tipos) == length(prior))
  stopifnot(abs(sum(prior) - 1) < 1e-6)

  list(
    tipos = tipos,
    prior = prior,
    mensajes = mensajes,
    acciones_receptor = acciones_receptor,
    pagos_emisor = pagos_emisor,
    pagos_receptor = pagos_receptor
  )
}

#' Verificar si un PBE es consistente
#' @param juego_senalizacion list (de nuevo_juego_senalizacion)
#' @param estrategia_emisor list nombrada: estrategia_emisor[[tipo]] = mensaje
#' @param estrategia_receptor list nombrada: estrategia_receptor[[mensaje]] = accion
#' @param creencias list nombrada: creencias[[mensaje]] = vector de probabilidades sobre tipos
#' @return list con verificaciones
verificar_pbe <- function(juego_senalizacion, estrategia_emisor,
                           estrategia_receptor, creencias) {
  errores <- character()

  # 1. Consistencia bayesiana: creencias actualizadas por regla de Bayes
  #    en el camino de equilibrio
  for (m in juego_senalizacion$mensajes) {
    # Tipos que envían m en equilibrio
    tipos_m <- names(estrategia_emisor)[
      vapply(estrategia_emisor, function(msg) msg == m, logical(1))
    ]

    if (length(tipos_m) > 0) {
      # Probabilidad de m: suma de prior[t] para t en tipos_m
      prob_m <- sum(juego_senalizacion$prior[juego_senalizacion$tipos %in% tipos_m])
      if (prob_m > 1e-10) {
        # Creencia bayesiana
        creencia_bayes <- sapply(juego_senalizacion$tipos, function(t) {
          if (t %in% tipos_m) {
            juego_senalizacion$prior[juego_senalizacion$tipos == t] / prob_m
          } else 0
        })
        # Comparar con creencia declarada
        if (!is.null(creencias[[m]])) {
          if (!all(abs(creencias[[m]] - creencia_bayes) < 1e-6)) {
            errores <- c(errores, sprintf(
              "Creencia inconsistente en mensaje '%s': declarada %s, bayesiana %s",
              m, paste(round(creencias[[m]], 3), collapse = ","),
              paste(round(creencia_bayes, 3), collapse = ",")
            ))
          }
        }
      }
    }
  }

  # 2. Optimalidad del emisor: cada tipo elige el mensaje que maximiza su pago
  #    dado la estrategia del receptor
  for (t in juego_senalizacion$tipos) {
    m_eq <- estrategia_emisor[[t]]
    a_eq <- estrategia_receptor[[m_eq]]
    pago_eq <- juego_senalizacion$pagos_emisor(t, m_eq, a_eq)

    for (m_alt in juego_senalizacion$mensajes) {
      a_alt <- estrategia_receptor[[m_alt]]
      pago_alt <- juego_senalizacion$pagos_emisor(t, m_alt, a_alt)
      if (pago_alt > pago_eq + 1e-10) {
        errores <- c(errores, sprintf(
          "Tipo '%s' prefiere desviarse a '%s': pago %g > %g",
          t, m_alt, pago_alt, pago_eq
        ))
      }
    }
  }

  # 3. Optimalidad del receptor: para cada mensaje, la acción es óptima
  #    dadas las creencias
  for (m in juego_senalizacion$mensajes) {
    a_eq <- estrategia_receptor[[m]]
    creencia <- creencias[[m]]
    if (is.null(creencia)) {
      errores <- c(errores, sprintf("Falta creencia para mensaje '%s'", m))
      next
    }

    # Pago esperado de cada acción dada la creencia
    pagos_acciones <- sapply(juego_senalizacion$acciones_receptor, function(a) {
      sum(sapply(seq_along(juego_senalizacion$tipos), function(k) {
        creencia[k] * juego_senalizacion$pagos_receptor(juego_senalizacion$tipos[k], m, a)
      }))
    })

    pago_eq <- pagos_acciones[which(juego_senalizacion$acciones_receptor == a_eq)]
    if (pago_eq < max(pagos_acciones) - 1e-10) {
      errores <- c(errores, sprintf(
        "Receptor no óptimo en mensaje '%s': acción '%s' da %g, mejor es %g",
        m, a_eq, pago_eq, max(pagos_acciones)
      ))
    }
  }

  list(
    es_pbe = length(errores) == 0,
    errores = errores
  )
}

#' Encontrar todos los PBE (para juegos pequeños)
encontrar_pbe <- function(juego_senalizacion) {
  # Estrategias puras del emisor: cada tipo elige un mensaje
  # Estrategias puras del receptor: cada mensaje -> acción

  n_tipos <- length(juego_senalizacion$tipos)
  n_mensajes <- length(juego_senalizacion$mensajes)
  n_acciones <- length(juego_senalizacion$acciones_receptor)

  # Todas las estrategias puras del emisor
  estrategias_emisor_todas <- expand.grid(
    replicate(n_tipos, juego_senalizacion$mensajes, simplify = FALSE),
    stringsAsFactors = FALSE
  )
  names(estrategias_emisor_todas) <- juego_senalizacion$tipos

  # Todas las estrategias puras del receptor
  estrategias_receptor_todas <- expand.grid(
    replicate(n_mensajes, juego_senalizacion$acciones_receptor, simplify = FALSE),
    stringsAsFactors = FALSE
  )
  names(estrategias_receptor_todas) <- juego_senalizacion$mensajes

  pbe_encontrados <- list()

  for (i in seq_len(nrow(estrategias_emisor_todas))) {
    ee <- as.list(estrategias_emisor_todas[i, ])
    for (j in seq_len(nrow(estrategias_receptor_todas))) {
      er <- as.list(estrategias_receptor_todas[j, ])

      # Calcular creencias bayesianas en el camino
      creencias <- list()
      for (m in juego_senalizacion$mensajes) {
        tipos_m <- names(ee)[vapply(ee, function(msg) msg == m, logical(1))]
        if (length(tipos_m) > 0) {
          prob_m <- sum(juego_senalizacion$prior[juego_senalizacion$tipos %in% tipos_m])
          if (prob_m > 1e-10) {
            creencias[[m]] <- sapply(juego_senalizacion$tipos, function(t) {
              if (t %in% tipos_m) {
                juego_senalizacion$prior[juego_senalizacion$tipos == t] / prob_m
              } else 0
            })
          }
        }
      }

      # Para mensajes fuera del camino, usar creencia arbitraria (e.g. prior)
      for (m in juego_senalizacion$mensajes) {
        if (is.null(creencias[[m]])) {
          creencias[[m]] <- juego_senalizacion$prior
        }
      }

      verif <- verificar_pbe(juego_senalizacion, ee, er, creencias)
      if (verif$es_pbe) {
        pbe_encontrados[[length(pbe_encontrados) + 1]] <- list(
          estrategia_emisor = ee,
          estrategia_receptor = er,
          creencias = creencias
        )
      }
    }
  }

  list(
    n_pbe = length(pbe_encontrados),
    pbe = pbe_encontrados
  )
}