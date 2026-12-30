# =============================================================================
# biblioteca.R
# Ejercicios curados del módulo 'dinamicos' con verificación automática.
# =============================================================================

ejercicios_dinamicos <- list(

  # ---------------------------------------------------------------------------
  # Ejercicio 1: Backward induction en Centipede simple
  # ---------------------------------------------------------------------------
  list(
    id = "din_01_bi_centipede",
    tipo = "dinamico",
    titulo = "Inducción hacia atrás en Centipede simple",
    enunciado = paste0(
      "Considera el árbol: J1 elige A (terminal: 1, 1) o B (J2 elige C: 2, 2 ",
      "o D: 3, 0). ¿Cuál es la acción de equilibrio de J1 en la raíz? ",
      "Responde con A o B."
    ),
    tipo_respuesta = "estructural",
    construir_juego = function() {
      nodos <- list(
        nuevo_nodo_decision("r", 1, c("A", "B"), list("t1", "n2")),
        nuevo_nodo_terminal("t1", c(1, 1)),
        nuevo_nodo_decision("n2", 2, c("C", "D"), list("t2", "t3")),
        nuevo_nodo_terminal("t2", c(2, 2)),
        nuevo_nodo_terminal("t3", c(3, 0))
      )
      nuevo_juego_dinamico_completo(nodos, raiz = "r")
    },
    solucion = function(juego) {
      res <- backward_induction(juego)
      res$spe
    },
    comparador = function(respuesta, solucion) {
      toupper(trimws(as.character(respuesta))) == toupper(solucion)
    },
    feedback = function(correcto, respuesta, solucion) {
      if (correcto) {
        "Correcto. J2 elige D (paga 3 > 2), anticipándolo J1 elige B (paga 3 > 1)."
      } else {
        sprintf("Incorrecto. Tu respuesta: %s. Pista: resuelve primero el nodo de J2.", respuesta)
      }
    },
    teoria_relacionada = c("spe")
  ),

  # ---------------------------------------------------------------------------
  # Ejercicio 2: Ultimátum
  # ---------------------------------------------------------------------------
  list(
    id = "din_02_ultimatum",
    tipo = "dinamico",
    titulo = "Ultimátum: oferta de equilibrio",
    enunciado = paste0(
      "J1 ofrece (5, 5) o (9, 1). J2 acepta o rechaza. Si rechaza, ambos obtienen 0. ",
      "¿Qué oferta hace J1 en el SPE? Responde: justa o injusta."
    ),
    tipo_respuesta = "estructural",
    construir_juego = function() {
      nodos <- list(
        nuevo_nodo_decision("r", 1, c("justa", "injusta"), list("n_justa", "n_injusta")),
        nuevo_nodo_decision("n_justa", 2, c("aceptar", "rechazar"), list("t1", "t2")),
        nuevo_nodo_terminal("t1", c(5, 5)),
        nuevo_nodo_terminal("t2", c(0, 0)),
        nuevo_nodo_decision("n_injusta", 2, c("aceptar", "rechazar"), list("t3", "t4")),
        nuevo_nodo_terminal("t3", c(9, 1)),
        nuevo_nodo_terminal("t4", c(0, 0))
      )
      nuevo_juego_dinamico_completo(nodos, raiz = "r")
    },
    solucion = function(juego) {
      res <- backward_induction(juego)
      res$spe
    },
    comparador = function(respuesta, solucion) {
      tolower(trimws(as.character(respuesta))) == tolower(solucion)
    },
    feedback = function(correcto, respuesta, solucion) {
      if (correcto) {
        "Correcto. J2 acepta (9,1) porque 1 > 0, anticipándolo J1 ofrece lo injusto."
      } else {
        sprintf("Incorrecto. Tu respuesta: %s. Pista: ¿aceptaría J2 una oferta de 1?", respuesta)
      }
    },
    teoria_relacionada = c("spe")
  ),

  # ---------------------------------------------------------------------------
  # Ejercicio 3: Entrada-Salida
  # ---------------------------------------------------------------------------
  list(
    id = "din_03_entrada_salida",
    tipo = "dinamico",
    titulo = "Entrada-Salida: decisión del entrante",
    enunciado = paste0(
      "El entrante (J2) decide entrar o no. Si entra, el incumbente (J1) elige ",
      "pelear (-1, -1) o acomodar (2, 1). Si no entra, (0, 5). ",
      "¿Qué hace el entrante en el SPE? Responde: entrar o no_entrar."
    ),
    tipo_respuesta = "estructural",
    construir_juego = function() {
      nodos <- list(
        nuevo_nodo_decision("r", 2, c("entrar", "no_entrar"), list("n_pelear", "t_no")),
        nuevo_nodo_decision("n_pelear", 1, c("pelear", "acomodar"), list("t_pelear", "t_acomodar")),
        nuevo_nodo_terminal("t_pelear", c(-1, -1)),
        nuevo_nodo_terminal("t_acomodar", c(2, 1)),
        nuevo_nodo_terminal("t_no", c(0, 5))
      )
      nuevo_juego_dinamico_completo(nodos, raiz = "r")
    },
    solucion = function(juego) {
      res <- backward_induction(juego)
      res$spe
    },
    comparador = function(respuesta, solucion) {
      tolower(trimws(as.character(respuesta))) == tolower(solucion)
    },
    feedback = function(correcto, respuesta, solucion) {
      if (correcto) {
        "Correcto. El incumbente acomoda (2 > -1), por lo que el entrante entra (1 > 0)."
      } else {
        sprintf("Incorrecto. Tu respuesta: %s. Pista: ¿pelearía el incumbente?", respuesta)
      }
    },
    teoria_relacionada = c("spe")
  ),

  # ---------------------------------------------------------------------------
  # Ejercicio 4: Coordinación dinámica
  # ---------------------------------------------------------------------------
  list(
    id = "din_04_coordinacion",
    tipo = "dinamico",
    titulo = "Coordinación dinámica: SPE",
    enunciado = paste0(
      "J1 elige A (J2 elige A: 2,2 o B: 0,0) o B (terminal: 1,1). ",
      "¿Qué acción elige J1 en el SPE? Responde con A o B."
    ),
    tipo_respuesta = "estructural",
    construir_juego = function() {
      nodos <- list(
        nuevo_nodo_decision("r", 1, c("A", "B"), list("n2", "t_b")),
        nuevo_nodo_decision("n2", 2, c("A", "B"), list("t_aa", "t_ab")),
        nuevo_nodo_terminal("t_aa", c(2, 2)),
        nuevo_nodo_terminal("t_ab", c(0, 0)),
        nuevo_nodo_terminal("t_b", c(1, 1))
      )
      nuevo_juego_dinamico_completo(nodos, raiz = "r")
    },
    solucion = function(juego) {
      res <- backward_induction(juego)
      res$spe
    },
    comparador = function(respuesta, solucion) {
      toupper(trimws(as.character(respuesta))) == toupper(solucion)
    },
    feedback = function(correcto, respuesta, solucion) {
      if (correcto) {
        "Correcto. J2 elige A (2 > 0), anticipándolo J1 elige A (2 > 1)."
      } else {
        sprintf("Incorrecto. Tu respuesta: %s. Pista: resuelve primero el nodo de J2.", respuesta)
      }
    },
    teoria_relacionada = c("spe")
  ),

  # ---------------------------------------------------------------------------
  # Ejercicio 5: PBE en señalización (Spence)
  # ---------------------------------------------------------------------------
  list(
    id = "din_05_pbe_spence",
    tipo = "dinamico",
    titulo = "PBE en señalización (mercado laboral)",
    enunciado = paste0(
      "Emisor con tipos alto/bajo (prior 0.5/0.5), mensajes educacion/sin_educacion, ",
      "acciones contratar/no_contratar. En el PBE separador, el tipo alto envía ",
      "educacion y el tipo bajo envía sin_educacion. ¿Qué acción elige el receptor ",
      "al ver educacion? Responde: contratar o no_contratar."
    ),
    tipo_respuesta = "estructural",
    construir_juego = function() {
      nuevo_juego_senalizacion(
        tipos = c("alto", "bajo"),
        prior = c(0.5, 0.5),
        mensajes = c("educacion", "sin_educacion"),
        acciones_receptor = c("contratar", "no_contratar"),
        pagos_emisor = function(tipo, msg, acc) {
          if (tipo == "alto") {
            if (msg == "educacion") if (acc == "contratar") 10 else 2
            else if (acc == "contratar") 6 else 4
          } else {
            if (msg == "educacion") if (acc == "contratar") 1 else -2
            else if (acc == "contratar") 3 else 0
          }
        },
        pagos_receptor = function(tipo, msg, acc) {
          if (acc == "contratar") {
            if (tipo == "alto") 5 else -3
          } else 0
        }
      )
    },
    solucion = function(juego) {
      # En el PBE separador, al ver educacion cree que es alto -> contrata
      "contratar"
    },
    comparador = function(respuesta, solucion) {
      tolower(trimws(as.character(respuesta))) == tolower(solucion)
    },
    feedback = function(correcto, respuesta, solucion) {
      if (correcto) {
        "Correcto. Si cree que es alto con probabilidad 1, contratar da 5 > 0."
      } else {
        sprintf("Incorrecto. Tu respuesta: %s. Pista: en el PBE separador, educacion revela tipo alto.", respuesta)
      }
    },
    teoria_relacionada = c("pbe")
  ),

  # ---------------------------------------------------------------------------
  # Ejercicio 6: PBE pooling
  # ---------------------------------------------------------------------------
  list(
    id = "din_06_pbe_pooling",
    tipo = "dinamico",
    titulo = "PBE pooling: acción del receptor",
    enunciado = paste0(
      "Si ambos tipos envían educacion (pooling), ¿qué acción elige el receptor ",
      "al ver educacion, dadas las creencias bayesianas (prior 0.5/0.5)? ",
      "Responde: contratar o no_contratar."
    ),
    tipo_respuesta = "estructural",
    construir_juego = function() {
      nuevo_juego_senalizacion(
        tipos = c("alto", "bajo"),
        prior = c(0.5, 0.5),
        mensajes = c("educacion", "sin_educacion"),
        acciones_receptor = c("contratar", "no_contratar"),
        pagos_emisor = function(tipo, msg, acc) {
          if (tipo == "alto") {
            if (msg == "educacion") if (acc == "contratar") 10 else 2
            else if (acc == "contratar") 6 else 4
          } else {
            if (msg == "educacion") if (acc == "contratar") 1 else -2
            else if (acc == "contratar") 3 else 0
          }
        },
        pagos_receptor = function(tipo, msg, acc) {
          if (acc == "contratar") {
            if (tipo == "alto") 5 else -3
          } else 0
        }
      )
    },
    solucion = function(juego) {
      # Pago esperado de contratar: 0.5*5 + 0.5*(-3) = 1 > 0 -> contratar
      "contratar"
    },
    comparador = function(respuesta, solucion) {
      tolower(trimws(as.character(respuesta))) == tolower(solucion)
    },
    feedback = function(correcto, respuesta, solucion) {
      if (correcto) {
        "Correcto. Contratar da 0.5*5 + 0.5*(-3) = 1 > 0."
      } else {
        sprintf("Incorrecto. Tu respuesta: %s. Pista: calcula el pago esperado de contratar con prior 0.5/0.5.", respuesta)
      }
    },
    teoria_relacionada = c("pbe")
  ),

  # ---------------------------------------------------------------------------
  # Ejercicio 7: Subasta de segundo precio
  # ---------------------------------------------------------------------------
  list(
    id = "din_07_subasta_vickrey",
    tipo = "dinamico",
    titulo = "Subasta de segundo precio: estrategia dominante",
    enunciado = paste0(
      "En una subasta de segundo precio con valores privados independientes, ",
      "¿cuál es la estrategia dominante? Responde: ofertar_valor o ofertar_cero."
    ),
    tipo_respuesta = "estructural",
    construir_juego = function() NULL,
    solucion = function(juego) "ofertar_valor",
    comparador = function(respuesta, solucion) {
      tolower(trimws(as.character(respuesta))) == tolower(solucion)
    },
    feedback = function(correcto, respuesta, solucion) {
      if (correcto) {
        "Correcto. Ofertar el valor es estrategia dominante en Vickrey."
      } else {
        sprintf("Incorrecto. Tu respuesta: %s. Pista: en Vickrey, pagas el segundo precio, no el tuyo.", respuesta)
      }
    },
    teoria_relacionada = c("subastas")
  )
)

#' Obtener un ejercicio dinámico por id
obtener_ejercicio_dinamico <- function(id) {
  for (ej in ejercicios_dinamicos) {
    if (ej$id == id) return(ej)
  }
  NULL
}

#' Listar ids de ejercicios dinámicos disponibles
listar_ejercicios_dinamicos <- function() {
  vapply(ejercicios_dinamicos, function(ej) ej$id, character(1))
}