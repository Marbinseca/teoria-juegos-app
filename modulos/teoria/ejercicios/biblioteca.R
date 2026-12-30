# =============================================================================
# Ejercicios del módulo 'teoria'
# =============================================================================

ejercicios_teoria <- list(
  list(
    id = "teoria_01",
    tipo = "estatico",
    enunciado = "Verifica que el perfil (C, C) es un equilibrio de Nash en el Dilema del Prisionero con $$T=5, R=3, P=1, S=0$$.",
    tipo_respuesta = "booleana",
    solucion = function() TRUE,
    comparador = function(respuesta, solucion) isTRUE(as.logical(respuesta)) == solucion,
    feedback = function(correcto, respuesta, solucion) {
      if (correcto) "Correcto. (C, C) es Nash porque desviarse da T=5 > R=3."
      else "Incorrecto. En (C, C), desviarse da T=5, que es mayor que R=3, así que no es Nash."
    },
    teoria_relacionada = c("equilibrio_nash")
  )
)