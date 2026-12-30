# =============================================================================
# esquema_datos.R
# Tipos de datos fundamentales y validaciones.
# Este archivo es ADITIVO: se pueden añadir tipos nuevos, pero no modificar
# los existentes sin romper la compatibilidad.
# =============================================================================

# --- Constructores de juegos ------------------------------------------------

#' Crear un juego estático (forma normal)
#' @param jugadores character vector con nombres de jugadores
#' @param estrategias list nombrada: estrategias[[jugador]] = character vector
#' @param pagos array n_estrategias_J1 x n_estrategias_J2 x n_jugadores
#' @param metadatos list opcional
#' @return objeto JuegoEstatico
nuevo_juego_estatico <- function(jugadores, estrategias, pagos, metadatos = list()) {
  estructura <- list(
    tipo = "estatico",
    jugadores = jugadores,
    estrategias = estrategias,
    pagos = pagos,
    metadatos = metadatos
  )
  class(estructura) <- c("JuegoEstatico", "Juego")
  validar_juego_estatico(estructura)
  estructura
}

#' Crear un juego dinámico (forma extensiva)
nuevo_juego_dinamico <- function(nodos, aristas, conjuntos_informacion = list(),
                                  creencias = list(), metadatos = list()) {
  estructura <- list(
    tipo = "dinamico",
    nodos = nodos,
    aristas = aristas,
    conjuntos_informacion = conjuntos_informacion,
    creencias = creencias,
    metadatos = metadatos
  )
  class(estructura) <- c("JuegoDinamico", "Juego")
  validar_juego_dinamico(estructura)
  estructura
}

#' Crear un juego repetido
nuevo_juego_repetido <- function(juego_base, horizonte = "infinito",
                                  delta = 0.9, estrategias = list(),
                                  metadatos = list()) {
  estructura <- list(
    tipo = "repetido",
    juego_base = juego_base,
    horizonte = horizonte,
    delta = delta,
    estrategias = estrategias,
    metadatos = metadatos
  )
  class(estructura) <- c("JuegoRepetido", "Juego")
  validar_juego_repetido(estructura)
  estructura
}

#' Crear un juego evolutivo
nuevo_juego_evolutivo <- function(juego_base, poblacion_inicial,
                                   proceso = "replicador", mutacion = 0,
                                   metadatos = list()) {
  estructura <- list(
    tipo = "evolutivo",
    juego_base = juego_base,
    poblacion_inicial = poblacion_inicial,
    proceso = proceso,
    mutacion = mutacion,
    metadatos = metadatos
  )
  class(estructura) <- c("JuegoEvolutivo", "Juego")
  validar_juego_evolutivo(estructura)
  estructura
}

# --- Validaciones -----------------------------------------------------------

validar_juego_estatico <- function(juego) {
  stopifnot(is.character(juego$jugadores), length(juego$jugadores) >= 2)
  stopifnot(is.list(juego$estrategias))
  stopifnot(all(juego$jugadores %in% names(juego$estrategias)))

  # pagos puede ser:
  #  - matrix (un solo jugador / caso particular)
  #  - array  (n-dimensional)
  #  - list de matrices/arrays (uno por jugador)
  pagos_ok <- is.matrix(juego$pagos) ||
              is.array(juego$pagos) ||
              (is.list(juego$pagos) &&
               length(juego$pagos) >= 1 &&
               all(vapply(juego$pagos, function(p) is.matrix(p) || is.array(p), logical(1))))

  if (!pagos_ok) {
    stop("pagos debe ser matriz, array o lista de matrices/arrays")
  }
  invisible(TRUE)
}

validar_juego_dinamico <- function(juego) {
  stopifnot(is.list(juego$nodos), length(juego$nodos) >= 1)
  stopifnot(is.list(juego$aristas), length(juego$aristas) >= 1)
  invisible(TRUE)
}

validar_juego_repetido <- function(juego) {
  stopifnot(inherits(juego$juego_base, "JuegoEstatico"))
  stopifnot(juego$delta >= 0 && juego$delta < 1)
  stopifnot(juego$horizonte %in% c("infinito", "finito"))
  invisible(TRUE)
}

validar_juego_evolutivo <- function(juego) {
  stopifnot(inherits(juego$juego_base, "JuegoEstatico"))
  stopifnot(juego$proceso %in% c("replicador", "moran"))
  stopifnot(juego$mutacion >= 0 && juego$mutacion <= 1)
  invisible(TRUE)
}

# --- Constructores de ejercicios -------------------------------------------

#' Crear un ejercicio
#' @param id character
#' @param tipo "estatico" | "dinamico" | "repetido" | "evolutivo"
#' @param enunciado character (LaTeX)
#' @param juego objeto Juego
#' @param tipo_respuesta "numerica" | "simbolica" | "estructural" | "conjunto" | "booleana"
#' @param solucion función que calcula la solución dinámicamente
#' @param comparador función que compara respuesta del usuario con solución
#' @param feedback función que genera feedback semántico
#' @param teoria_relacionada character vector
nuevo_ejercicio <- function(id, tipo, enunciado, juego, tipo_respuesta,
                             solucion, comparador, feedback, teoria_relacionada = character()) {
  estructura <- list(
    id = id,
    tipo = tipo,
    enunciado = enunciado,
    juego = juego,
    tipo_respuesta = tipo_respuesta,
    solucion = solucion,
    comparador = comparador,
    feedback = feedback,
    teoria_relacionada = teoria_relacionada
  )
  class(estructura) <- c("Ejercicio")
  estructura
}

# --- Utilidades de comparación ---------------------------------------------

#' Comparar dos números con tolerancia
iguales_numericos <- function(a, b, tol = 1e-6) {
  abs(a - b) < tol
}

#' Comparar dos vectores numéricos con tolerancia
iguales_vectores <- function(a, b, tol = 1e-6) {
  length(a) == length(b) && all(abs(a - b) < tol)
}

#' Comparar dos conjuntos (sin orden)
iguales_conjuntos <- function(a, b, tol = 1e-6) {
  if (length(a) != length(b)) return(FALSE)
  a_ord <- sort(a)
  b_ord <- sort(b)
  all(abs(a_ord - b_ord) < tol)
}

# --- Juegos dinámicos: constructores y validaciones ------------------------

#' Crear un nodo de decisión
nuevo_nodo_decision <- function(id, jugador, acciones, hijos = list(),
                                 conjunto_info = NULL) {
  list(
    id = id,
    tipo = "decision",
    jugador = jugador,
    acciones = acciones,
    hijos = hijos,
    conjunto_info = conjunto_info
  )
}

#' Crear un nodo terminal
nuevo_nodo_terminal <- function(id, pagos) {
  list(
    id = id,
    tipo = "terminal",
    pagos = pagos
  )
}

#' Crear un conjunto de información
nuevo_conjunto_info <- function(id, nodos, jugador) {
  list(
    id = id,
    nodos = nodos,
    jugador = jugador
  )
}

#' Crear un juego dinámico completo
#' @param nodos lista de nodos (decisión y terminal)
#' @param raiz id del nodo raíz
#' @param conjuntos_informacion lista de conjuntos de información
#' @param creencias lista nombrada: creencias[[conjunto_id]] = distribución
#' @param metadatos list opcional
nuevo_juego_dinamico_completo <- function(nodos, raiz, conjuntos_informacion = list(),
                                           creencias = list(), metadatos = list()) {
  estructura <- list(
    tipo = "dinamico",
    nodos = nodos,
    raiz = raiz,
    conjuntos_informacion = conjuntos_informacion,
    creencias = creencias,
    metadatos = metadatos
  )
  class(estructura) <- c("JuegoDinamico", "Juego")
  validar_juego_dinamico_completo(estructura)
  estructura
}

validar_juego_dinamico_completo <- function(juego) {
  stopifnot(is.list(juego$nodos), length(juego$nodos) >= 1)
  stopifnot(is.character(juego$raiz), length(juego$raiz) == 1)
  ids <- vapply(juego$nodos, function(n) n$id, character(1))
  stopifnot(juego$raiz %in% ids)
  invisible(TRUE)
}

#' Obtener un nodo por id
obtener_nodo <- function(juego, id) {
  for (n in juego$nodos) {
    if (n$id == id) return(n)
  }
  NULL
}

#' Obtener el conjunto de información de un nodo
obtener_conjunto_info <- function(juego, nodo_id) {
  for (ci in juego$conjuntos_informacion) {
    if (nodo_id %in% ci$nodos) return(ci)
  }
  NULL
}

# --- Juegos repetidos: constructores y validaciones ------------------------

#' Crear un juego repetido
#' @param juego_base JuegoEstatico
#' @param horizonte "infinito" | "finito"
#' @param delta factor de descuento en (0,1)
#' @param T número de períodos si horizonte == "finito"
#' @param estrategias lista de estrategias (reglas) opcional
#' @param metadatos list opcional
nuevo_juego_repetido_completo <- function(juego_base, horizonte = "infinito",
                                           delta = 0.9, T = NULL,
                                           estrategias = list(), metadatos = list()) {
  if (!inherits(juego_base, "JuegoEstatico")) {
    stop("juego_base debe ser un JuegoEstatico")
  }
  if (delta < 0 || delta >= 1) {
    stop("delta debe estar en [0, 1)")
  }
  if (horizonte == "finito" && (is.null(T) || T < 1)) {
    stop("Para horizonte finito, T debe ser >= 1")
  }
  estructura <- list(
    tipo = "repetido",
    juego_base = juego_base,
    horizonte = horizonte,
    delta = delta,
    T = T,
    estrategias = estrategias,
    metadatos = metadatos
  )
  class(estructura) <- c("JuegoRepetido", "Juego")
  estructura
}

#' Obtener la matriz de pagos de un juego base (2 jugadores)
pagos_juego_base <- function(juego_base) {
  if (length(juego_base$jugadores) != 2) {
    stop("Solo se soportan juegos base de 2 jugadores por ahora")
  }
  list(A = juego_base$pagos[[1]], B = juego_base$pagos[[2]])
}

# --- Juegos evolutivos: constructores y validaciones -----------------------

#' Crear un juego evolutivo
#' @param juego_base JuegoEstatico (simétrico o asimétrico)
#' @param poblacion_inicial list nombrada: poblacion_inicial[[estrategia]] = frecuencia
#' @param proceso "replicador" | "moran"
#' @param mutacion tasa de mutación (0 a 1)
#' @param N tamaño de población (para Moran)
#' @param metadatos list opcional
nuevo_juego_evolutivo_completo <- function(juego_base, poblacion_inicial,
                                            proceso = "replicador",
                                            mutacion = 0,
                                            N = 100,
                                            metadatos = list()) {
  if (!inherits(juego_base, "JuegoEstatico")) {
    stop("juego_base debe ser un JuegoEstatico")
  }
  if (abs(sum(unlist(poblacion_inicial)) - 1) > 1e-6) {
    stop("Las frecuencias de poblacion_inicial deben sumar 1")
  }
  if (mutacion < 0 || mutacion > 1) {
    stop("mutacion debe estar en [0, 1]")
  }
  estructura <- list(
    tipo = "evolutivo",
    juego_base = juego_base,
    poblacion_inicial = poblacion_inicial,
    proceso = proceso,
    mutacion = mutacion,
    N = N,
    metadatos = metadatos
  )
  class(estructura) <- c("JuegoEvolutivo", "Juego")
  estructura
}

#' Obtener la matriz de pagos simétrica de un juego base (para evolutivos)
#' @param juego_base JuegoEstatico
#' @return matrix (n x n) de pagos para el jugador 1 (asumiendo simetría)
matriz_pagos_evolutiva <- function(juego_base) {
  if (length(juego_base$jugadores) != 2) {
    stop("Solo se soportan juegos base de 2 jugadores por ahora")
  }
  A <- juego_base$pagos[[1]]
  if (!is.matrix(A)) stop("pagos[[1]] debe ser una matriz")
  A
}

#' Verificar si un juego base es simétrico
es_juego_simetrico <- function(juego_base) {
  if (length(juego_base$jugadores) != 2) return(FALSE)
  A <- juego_base$pagos[[1]]
  B <- juego_base$pagos[[2]]
  is.matrix(A) && is.matrix(B) && nrow(A) == ncol(A) && all(abs(A - t(B)) < 1e-10)
}

# --- Constantes -------------------------------------------------------------

TIPOS_JUEGO <- c("estatico", "dinamico", "repetido", "evolutivo")
TIPOS_RESPUESTA <- c("numerica", "simbolica", "estructural", "conjunto", "booleana")