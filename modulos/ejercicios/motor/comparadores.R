# =============================================================================
# comparadores.R
# Comparadores genéricos para verificar respuestas de ejercicios.
# =============================================================================

#' Comparador numérico
comparar_numerico <- function(respuesta, solucion, tol = 1e-3) {
  tryCatch({
    r <- as.numeric(respuesta)
    s <- as.numeric(solucion)
    !is.na(r) && !is.na(s) && abs(r - s) < tol
  }, error = function(e) FALSE)
}

#' Comparador booleano
comparar_booleano <- function(respuesta, solucion) {
  r <- tolower(trimws(as.character(respuesta)))
  if (r %in% c("si", "sí", "true", "verdadero", "1")) r <- TRUE
  else if (r %in% c("no", "false", "falso", "0")) r <- FALSE
  else return(FALSE)
  isTRUE(r) == isTRUE(as.logical(solucion))
}

#' Comparador estructural (etiquetas, perfiles)
comparar_estructural <- function(respuesta, solucion) {
  norm <- function(x) gsub("\\s+", "", toupper(as.character(x)))
  r <- norm(respuesta)
  s <- norm(solucion)
  any(r == s)
}

#' Comparador de conjuntos (sin orden)
comparar_conjunto <- function(respuesta, solucion, tol = 1e-3) {
  if (length(respuesta) != length(solucion)) return(FALSE)
  r <- sort(as.numeric(respuesta))
  s <- sort(as.numeric(solucion))
  all(abs(r - s) < tol)
}

#' Comparador genérico (dispatcher según tipo)
comparar_respuesta <- function(respuesta, solucion, tipo_respuesta) {
  switch(tipo_respuesta,
    "numerica" = comparar_numerico(respuesta, solucion),
    "booleana" = comparar_booleano(respuesta, solucion),
    "estructural" = comparar_estructural(respuesta, solucion),
    "conjunto" = comparar_conjunto(respuesta, solucion),
    "simbolica" = comparar_estructural(respuesta, solucion),
    FALSE
  )
}