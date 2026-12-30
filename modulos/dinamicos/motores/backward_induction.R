# =============================================================================
# backward_induction.R
# Inducción hacia atrás en juegos con información perfecta.
# =============================================================================

#' Inducción hacia atrás en un árbol con información perfecta
#' @param juego JuegoDinamico con información perfecta
#' @return list con SPE y camino de equilibrio
backward_induction <- function(juego) {
  # Verificar que no haya conjuntos de información no triviales
  if (length(juego$conjuntos_informacion) > 0) {
    # Si hay conjuntos de información, usar spe() en su lugar
    log_warn("Juego con conjuntos de información: usar spe() en su lugar")
  }

  # Resolver recursivamente desde la raíz
  resultado <- resolver_nodo(juego, juego$raiz)

  list(
    spe = resultado$accion,
    pagos = resultado$pagos,
    camino = resultado$camino,
    estrategias = resultado$estrategias
  )
}

#' Resolver un nodo recursivamente
resolver_nodo <- function(juego, nodo_id) {
  nodo <- obtener_nodo(juego, nodo_id)
  if (is.null(nodo)) stop(sprintf("Nodo no encontrado: %s", nodo_id))

  # Nodo terminal: devolver pagos
  if (nodo$tipo == "terminal") {
    return(list(
      accion = NULL,
      pagos = nodo$pagos,
      camino = character(),
      estrategias = list()
    ))
  }

  # Nodo de decisión: resolver hijos y elegir mejor acción
  resultados_hijos <- lapply(seq_along(nodo$acciones), function(k) {
    hijo_id <- nodo$hijos[[k]]
    res <- resolver_nodo(juego, hijo_id)
    list(
      accion = nodo$acciones[k],
      hijo_id = hijo_id,
      res = res
    )
  })

  # Pagos de cada acción para el jugador del nodo
  pagos_acciones <- vapply(resultados_hijos, function(rh) {
    rh$res$pagos[nodo$jugador]
  }, numeric(1))

  # Elegir acción que maximiza el pago del jugador
  mejor_idx <- which.max(pagos_acciones)
  mejor <- resultados_hijos[[mejor_idx]]

  list(
    accion = mejor$accion,
    pagos = mejor$res$pagos,
    camino = c(mejor$accion, mejor$res$camino),
    estrategias = c(
      setNames(list(mejor$accion), nodo_id),
      mejor$res$estrategias
    )
  )
}

#' Verificar si un perfil de estrategias es SPE
#' @param juego JuegoDinamico
#' @param perfil list nombrada: perfil[[nodo_id]] = accion
es_spe <- function(juego, perfil) {
  # Verificar que en cada nodo, la acción del perfil es óptima dado el perfil
  # en los subjuegos
  for (nodo in juego$nodos) {
    if (nodo$tipo != "decision") next
    accion_perfil <- perfil[[nodo$id]]
    if (is.null(accion_perfil)) return(FALSE)

    # Calcular pago de seguir el perfil desde este nodo
    pago_perfil <- evaluar_perfil(juego, nodo$id, perfil)[nodo$jugador]

    # Verificar que ninguna desviación unilateral mejora
    for (accion_alt in nodo$acciones) {
      if (accion_alt == accion_perfil) next
      perfil_alt <- perfil
      perfil_alt[[nodo$id]] <- accion_alt
      pago_alt <- evaluar_perfil(juego, nodo$id, perfil_alt)[nodo$jugador]
      if (pago_alt > pago_perfil + 1e-10) {
        return(FALSE)
      }
    }
  }
  TRUE
}

#' Evaluar un perfil desde un nodo
evaluar_perfil <- function(juego, nodo_id, perfil) {
  nodo <- obtener_nodo(juego, nodo_id)
  if (nodo$tipo == "terminal") return(nodo$pagos)
  accion <- perfil[[nodo$id]]
  if (is.null(accion)) {
    stop(sprintf("Perfil incompleto en nodo %s", nodo$id))
  }
  idx <- which(nodo$acciones == accion)
  if (length(idx) == 0) {
    stop(sprintf("Acción '%s' no válida en nodo %s", accion, nodo$id))
  }
  evaluar_perfil(juego, nodo$hijos[[idx]], perfil)
}