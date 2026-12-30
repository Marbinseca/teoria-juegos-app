# Teoría de Juegos Avanzada

Aplicación interactiva construida con R y Shiny para explorar conceptos y métodos de teoría de juegos. Incluye módulos de teoría, juegos estáticos, dinámicos, repetidos y evolutivos, una biblioteca de juegos, un laboratorio de análisis, ejercicios autocorregibles e informes.

## Consulta en línea

La aplicación está publicada y puede consultarse directamente desde el navegador, sin necesidad de instalar R ni los paquetes:

🔗 **[Teoría de Juegos Avanzada](https://connect.posit.cloud/mseca/content/01a2c94b-55b1-7ef8-166b-257a667c3549)**

## Requisitos

- R instalado.
- Los paquetes de R enumerados en [`requirements.txt`](requirements.txt).
- Para exportar informes PDF se necesita además una instalación de LaTeX.
  La ruta de exportación PDF basada en `pagedown` también requiere Chrome o Chromium; si no está disponible, se usa la alternativa de `rmarkdown`.

`requirements.txt` contiene paquetes de **R**; no es un archivo de dependencias de Python y no debe instalarse con `pip`.

## Instalación y ejecución

Abre R o RStudio en la carpeta raíz del proyecto y ejecuta:

```r
paquetes <- scan(
  "requirements.txt",
  what = character(),
  comment.char = "#",
  quiet = TRUE
)
install.packages(paquetes)
shiny::runApp(".")
```

La aplicación lee su configuración desde `datos/config/` y los juegos desde `datos/juegos_clasicos/`. Los archivos JSON vacíos se omiten del catálogo.

## Pruebas

Las pruebas usan `testthat`. Desde la raíz del proyecto, ejecuta las pruebas principales con:

```r
testthat::test_dir("tests/testthat")
```

También hay pruebas específicas en las carpetas `tests/` de cada módulo bajo `modulos/`.

## Estructura del proyecto

- `app.R`: punto de entrada e inicialización de la aplicación.
- `R/`: configuración, registro, eventos y carga de módulos.
- `modulos/`: interfaz, lógica, visualizaciones y pruebas organizadas por tema.
- `datos/`: configuración y catálogo de juegos.
- `www/`: recursos estáticos de la interfaz.

## Capacidades principales

- **Juegos estáticos**: Nash puro y mixto (2×2 y n×m), dominancia estricta y débil, eliminación iterativa, racionalizabilidad, minimax (programación lineal), trembling hand perfect equilibrium.
- **Juegos dinámicos**: inducción hacia atrás, SPE, PBE en juegos de señalización, Intuitive Criterion (Cho-Kreps), refinamientos D1/D2, subastas de primer y segundo precio.
- **Juegos repetidos**: Folk Theorem general (envolvente convexa + minmax), δ crítico, optimal penal codes (Abreu), juegos repetidos finitos (paradoja de la cadena), simulación de estrategias (grim trigger, tit-for-tat).
- **Juegos evolutivos**: dinámica de replicador, ESS (puras y mixtas), mutación-selección, proceso de Moran (simulación estocástica y probabilidad de fijación), juegos asimétricos.
- **Biblioteca**: catálogo de 14 juegos clásicos en JSON (Dilema del Prisionero, Halcón-Paloma, Batalla de Sexos, Matching Pennies, Ultimátum, Dictador, Centipede, Entrada-Salida, Cournot, Bertrand, Señalización, Subasta, Negociación, Bienes Públicos).
- **Laboratorio**: análisis de sensibilidad paramétrica y comparación de escenarios.
- **Ejercicios**: motor global con verificación automática, feedback semántico y seguimiento de progreso.
- **Informe**: exportación a HTML, LaTeX y PDF con teoría, resultados y ejercicios resueltos.
- **Teoría**: secciones completas en LaTeX renderizadas con MathJax.

## Notas técnicas

- Renderizado LaTeX: MathJax 3 cargado desde CDN; www/js/mathjax_config.js debe cargarse antes que el CDN.

- CSS del sidebar: se integra al tema con bslib::bs_add_rules() para ganar en cascada a Bootstrap 5.

- Orden de carga: motores/, visualizaciones/, ejercicios/, catalogo/ se cargan automáticamente para cada módulo (incluyendo la carpeta motor/ singular de ejercicios).

- Eventos del bus: juego_seleccionado, equilibrio_calculado, ejercicio_resuelto, teoria_renderizada, parametros_globales_cambiados, informe_solicitado.

- Iconos: se usan iconos válidos de Font Awesome 6 (por ejemplo hand-point-right en lugar de hand-wave).

## Licencia

Consulta el archivo LICENSE en la raíz del proyecto.