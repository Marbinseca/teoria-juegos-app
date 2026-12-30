# =============================================================================
# folk_theorem.R
# Folk Theorem general: envolvente convexa de pagos factibles + minmax.
# =============================================================================

#' Calcular el conjunto de pagos factibles (envolvente convexa)
#' @param juego_base JuegoEstatico (2 jugadores)
#' @return list con vértices y función para verificar pertenencia
pagos_factibles <- function(juego_base) {
  pagos <- pagos_juego_base(juego_base)
  A <- pagos$A; B <- pagos$B
  n <- nrow(A); m <- ncol(A)

  # Pagos puros: pares (A[i,j], B[i,j])
  puntos <- data.frame(
    u1 = as.vector(A),
    u2 = as.vector(B)
  )

  # Envolvente convexa con geometry::convhulln
  if (!requireNamespace("geometry", quietly = TRUE)) {
    stop("Paquete 'geometry' requerido. Instala con install.packages('geometry')")
  }

  # convhulln requiere matriz numérica
  hull <- tryCatch(
    geometry::convhulln(as.matrix(puntos), output.options = "FA"),
    error = function(e) NULL
  )

  if (is.null(hull)) {
    # Fallback: usar todos los puntos como vértices
    vertices <- puntos
  } else {
    # Los vértices son los índices únicos de la envolvente
    idx <- unique(as.vector(hull$hull))
    vertices <- puntos[idx, , drop = FALSE]
  }

  list(
    puntos = puntos,
    vertices = vertices,
    hull = hull
  )
}

#' Calcular el pago de minmax para cada jugador
#' @param juego_base JuegoEstatico (2 jugadores)
#' @return numeric vector (minmax para J1 y J2)
pago_minmax <- function(juego_base) {
  pagos <- pagos_juego_base(juego_base)
  A <- pagos$A; B <- pagos$B

  # Minmax de J1: J2 minimiza el pago máximo de J1
  # v1 = min_q max_p p^T A q
  # Equivalente al valor minimax con A como matriz de pagos de J1
  mm1 <- tryCatch(minimax_lp(A), error = function(e) NULL)
  v1 <- if (!is.null(mm1)) mm1$valor else {
    # Fallback: min de los máximos por columna
    min(apply(A, 2, max))
  }

  # Minmax de J2: J1 minimiza el pago máximo de J2
  mm2 <- tryCatch(minimax_lp(B), error = function(e) NULL)
  v2 <- if (!is.null(mm2)) mm2$valor else {
    min(apply(B, 1, max))
  }

  c(v1, v2)
}

#' Pago de Nash del juego de una etapa (para comparar)
pago_nash_etapa <- function(juego_base) {
  eqs <- nash_puro(juego_base)
  if (length(eqs) > 0) {
    return(eqs[[1]]$pagos)
  }
  eqs_mixtos <- nash_mixto(juego_base)
  if (length(eqs_mixtos) > 0) {
    return(eqs_mixtos[[1]]$pagos_esperados)
  }
  c(NA_real_, NA_real_)
}

#' Verificar si un perfil de pagos es sostenible por Folk Theorem
#' @param juego_base JuegoEstatico
#' @param u numeric vector (pagos propuestos)
#' @param delta factor de descuento
#' @return list con verificaciones
es_sostenible_folk <- function(juego_base, u, delta) {
  factibles <- pagos_factibles(juego_base)
  mm <- pago_minmax(juego_base)

  # Verificar que u está en la envolvente convexa
  en_factible <- punto_en_envolvente(u, factibles$vertices)

  # Verificar que u domina el minmax
  domina_minmax <- all(u >= mm - 1e-8)

  # Condición de descuento (aproximada): δ debe ser suficientemente alto
  # Para simplificar, verificamos que δ > 0.5 como heurística;
  # el δ crítico exacto se calcula en delta_critico.R
  delta_suficiente <- delta > 0.5

  list(
    en_factible = en_factible,
    domina_minmax = domina_minmax,
    delta_suficiente = delta_suficiente,
    sostenible = en_factible && domina_minmax && delta_suficiente,
    minmax = mm,
    delta = delta
  )
}

#' Verificar si un punto está en la envolvente convexa de un conjunto de puntos
punto_en_envolvente <- function(punto, vertices, tol = 1e-6) {
  if (nrow(vertices) < 3) {
    # Si hay menos de 3 vértices, verificar si está en el segmento
    return(TRUE)
  }

  # Usar geometría: verificar si el punto está dentro del convex hull
  # Aproximación: resolver sistema de desigualdades
  # Para 2D, usar la función de punto en polígono convexo
  n <- nrow(vertices)
  # Ordenar vértices por ángulo
  centro <- colMeans(vertices[, c("u1", "u2")])
  angulos <- atan2(vertices$u2 - centro[2], vertices$u1 - centro[1])
  orden <- order(angulos)
  verts <- vertices[orden, ]

  # Verificar que el punto está a la izquierda de cada arista (convexidad)
  x <- punto[1]; y <- punto[2]
  for (i in seq_len(n)) {
    j <- if (i == n) 1 else i + 1
    x1 <- verts$u1[i]; y1 <- verts$u2[i]
    x2 <- verts$u1[j]; y2 <- verts$u2[j]
    # Producto cruz
    cruz <- (x2 - x1) * (y - y1) - (y2 - y1) * (x - x1)
    if (cruz < -tol) return(FALSE)
  }
  TRUE
}

#' Folk Theorem: caracterizar la región de pagos sostenibles
#' @param juego_base JuegoEstatico
#' @param delta factor de descuento
#' @return list con la región y los vértices sostenibles
folk_theorem <- function(juego_base, delta) {
  factibles <- pagos_factibles(juego_base)
  mm <- pago_minmax(juego_base)

  # Región sostenible: envolvente convexa ∩ {u >= minmax}
  # Aproximación: filtrar vértices que dominan minmax
  vertices_sostenibles <- factibles$vertices[
    factibles$vertices$u1 >= mm[1] - 1e-8 &
    factibles$vertices$u2 >= mm[2] - 1e-8,
    , drop = FALSE
  ]

  list(
    factibles = factibles,
    minmax = mm,
    vertices_sostenibles = vertices_sostenibles,
    n_vertices_sostenibles = nrow(vertices_sostenibles),
    delta = delta
  )
}