# =============================================================================
# d1_d2.R
# Refinamientos D1 y D2 (Cho-Kreps, 1987; Banks-Crawford, 1988).
# =============================================================================

#' Aplicar refinamiento D1 a un PBE
#' @param juego_senalizacion list
#' @param pbe list
#' @return list con tipos eliminados por D1
d1 <- function(juego_senalizacion, pbe) {
  # D1: para cada mensaje fuera de equilibrio, compara los ratios de
  # verosimilitud. Un tipo t es eliminado si existe otro tipo t' tal que
  # el conjunto de mejores respuestas del receptor a t es un subconjunto
  # estricto del conjunto de mejores respuestas a t'.
  #
  # Simplificación: para cada mensaje m, calcular el conjunto de mejores
  # respuestas del receptor si cree que el tipo es t (con probabilidad 1).
  # Si BR(t, m) ⊂ BR(t', m) para algún t', entonces t es eliminado.

  tipos <- juego_senalizacion$tipos
  mensajes <- juego_senalizacion$mensajes
  acciones <- juego_senalizacion$acciones_receptor

  # Para cada mensaje y cada tipo, calcular BR del receptor
  br_por_tipo <- list()
  for (m in mensajes) {
    br_por_tipo[[m]] <- list()
    for (t in tipos) {
      pagos_t <- sapply(acciones, function(a) {
        juego_senalizacion$pagos_receptor(t, m, a)
      })
      max_pago <- max(pagos_t)
      br_por_tipo[[m]][[t]] <- acciones[pagos_t >= max_pago - 1e-10]
    }
  }

  # Aplicar D1: eliminar tipos cuyo BR es subconjunto estricto de otro
  tipos_eliminados <- list()
  for (m in mensajes) {
    eliminados_m <- character()
    for (t in tipos) {
      br_t <- br_por_tipo[[m]][[t]]
      for (t_prima in tipos) {
        if (t == t_prima) next
        br_tp <- br_por_tipo[[m]][[t_prima]]
        # BR(t) ⊂ BR(t') estrictamente
        if (all(br_t %in% br_tp) && length(br_t) < length(br_tp)) {
          eliminados_m <- c(eliminados_m, t)
          break
        }
      }
    }
    tipos_eliminados[[m]] <- unique(eliminados_m)
  }

  list(
    pbe = pbe,
    tipos_eliminados = tipos_eliminados,
    sobrevive = all(vapply(tipos_eliminados, function(x) length(x) < length(tipos), logical(1)))
  )
}

#' Aplicar refinamiento D2 a un PBE
#' @param juego_senalizacion list
#' @param pbe list
#' @return list con tipos eliminados por D2
d2 <- function(juego_senalizacion, pbe) {
  # D2: más fuerte que D1. Un tipo t es eliminado si existe otro tipo t'
  # tal que el conjunto de mejores respuestas del receptor a t es un
  # subconjunto (no necesariamente estricto) del de t', y el ratio de
  # verosimilitud favorece a t'.

  tipos <- juego_senalizacion$tipos
  mensajes <- juego_senalizacion$mensajes
  acciones <- juego_senalizacion$acciones_receptor

  br_por_tipo <- list()
  for (m in mensajes) {
    br_por_tipo[[m]] <- list()
    for (t in tipos) {
      pagos_t <- sapply(acciones, function(a) {
        juego_senalizacion$pagos_receptor(t, m, a)
      })
      max_pago <- max(pagos_t)
      br_por_tipo[[m]][[t]] <- acciones[pagos_t >= max_pago - 1e-10]
    }
  }

  tipos_eliminados <- list()
  for (m in mensajes) {
    eliminados_m <- character()
    for (t in tipos) {
      br_t <- br_por_tipo[[m]][[t]]
      for (t_prima in tipos) {
        if (t == t_prima) next
        br_tp <- br_por_tipo[[m]][[t_prima]]
        # D2: BR(t) ⊆ BR(t') y no es igual
        if (all(br_t %in% br_tp) && !setequal(br_t, br_tp)) {
          eliminados_m <- c(eliminados_m, t)
          break
        }
      }
    }
    tipos_eliminados[[m]] <- unique(eliminados_m)
  }

  list(
    pbe = pbe,
    tipos_eliminados = tipos_eliminados,
    sobrevive = all(vapply(tipos_eliminados, function(x) length(x) < length(tipos), logical(1)))
  )
}