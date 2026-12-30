# =============================================================================
# generador.R
# Generador de ejercicios aleatorios (reutiliza generadores de cada módulo).
# =============================================================================

#' Generar un ejercicio aleatorio del tipo especificado
#' @param tipo "estatico" | "dinamico" | "repetido" | "evolutivo"
#' @return list con el ejercicio generado
generar_ejercicio_aleatorio <- function(tipo) {
  switch(tipo,
    "estatico" = {
      if (exists("generar_ejercicio_nash_puro")) {
        generar_ejercicio_nash_puro(sample(2:3, 1))
      } else NULL
    },
    "dinamico" = {
      if (exists("generar_ejercicio_bi")) {
        generar_ejercicio_bi()
      } else NULL
    },
    "repetido" = {
      if (exists("generar_ejercicio_delta")) {
        generar_ejercicio_delta()
      } else NULL
    },
    "evolutivo" = {
      if (exists("generar_ejercicio_ess")) {
        generar_ejercicio_ess()
      } else NULL
    },
    NULL
  )
}