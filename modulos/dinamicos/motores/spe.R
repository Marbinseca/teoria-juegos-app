# =============================================================================
# spe.R
# Subgame Perfect Equilibrium en juegos con conjuntos de información.
# =============================================================================

#' Encontrar todos los SPE (para juegos pequeños)
#' @param juego JuegoDinamico
#' @param max_perfiles integer (límite para búsqueda exhaustiva)
#' @return list con SPE encontrados
spe <- function(juego, max_perfiles = 10000) {
  # Obtener todos los nodos de decisión
  nodos_decision <- Filter(function(n) n$tipo == "decision", juego$nodos)

  # Generar todas las combinaciones de acciones (perfiles)
  acciones_por_nodo <- lapply(nodos_decision, function(n) n$acciones)
  nombres_nodos <- vapply(nodos_decision, function(n) n$id, character(1))

  grid <- expand.grid(acciones_por_nodo, stringsAsFactors = FALSE)
  if (nrow(grid) > max_perfiles) {
    stop(sprintf("Demasiados perfiles (%d). Aumenta max_perfiles o usa otro método.", nrow(grid)))
  }

  # Evaluar cada perfil
  spe_encontrados <- list()
  for (k in seq_len(nrow(grid))) {
    perfil <- setNames(as.list(as.character(grid[k, ])), nombres_nodos)
    if (es_spe(juego, perfil)) {
      spe_encontrados[[length(spe_encontrados) + 1]] <- perfil
    }
  }

  list(
    n_spe = length(spe_encontrados),
    spe = spe_encontrados
  )
}

#' Verificar si un juego tiene información perfecta
es_info_perfecta <- function(juego) {
  # Información perfecta: cada conjunto de información tiene un solo nodo
  all(vapply(juego$conjuntos_informacion, function(ci) {
    length(ci$nodos) == 1
  }, logical(1)))
}

#' Obtener subjuegos propios
subjuegos_propios <- function(juego) {
  # Un subjuego está definido por un nodo que no pertenece a ningún
  # conjunto de información no trivial
  nodos_en_ci <- unlist(lapply(juego$conjuntos_informacion, function(ci) {
    if (length(ci$nodos) > 1) ci$nodos else character()
  }))

  nodos_decision <- Filter(function(n) {
    n$tipo == "decision" && !(n$id %in% nodos_en_ci)
  }, juego$nodos)

  nodos_decision
}