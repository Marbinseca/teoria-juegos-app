# =============================================================================
# filtros.R
# Filtros y búsqueda en el catálogo de juegos.
# =============================================================================

#' Filtrar catálogo por tipo
#' @param catalogo list
#' @param tipo character ("estatico" | "dinamico" | "repetido" | "evolutivo")
filtrar_por_tipo <- function(catalogo, tipo) {
  if (is.null(tipo) || tipo == "todos") return(catalogo)
  Filter(function(j) j$tipo == tipo, catalogo)
}

#' Filtrar catálogo por etiqueta
#' @param catalogo list
#' @param etiqueta character
filtrar_por_etiqueta <- function(catalogo, etiqueta) {
  if (is.null(etiqueta) || etiqueta == "todas") return(catalogo)
  Filter(function(j) {
    !is.null(j$tags) && etiqueta %in% j$tags
  }, catalogo)
}

#' Buscar por texto en nombre/descripcion
#' @param catalogo list
#' @param texto character
buscar_en_catalogo <- function(catalogo, texto) {
  if (is.null(texto) || nchar(texto) == 0) return(catalogo)
  texto <- tolower(texto)
  Filter(function(j) {
    grepl(texto, tolower(j$nombre), fixed = TRUE) ||
    grepl(texto, tolower(j$descripcion), fixed = TRUE)
  }, catalogo)
}

#' Obtener etiquetas únicas del catálogo
etiquetas_catalogo <- function(catalogo) {
  tags <- unlist(lapply(catalogo, function(j) j$tags))
  unique(tags)
}

#' Obtener tipos únicos del catálogo
tipos_catalogo <- function(catalogo) {
  unique(vapply(catalogo, function(j) j$tipo, character(1)))
}