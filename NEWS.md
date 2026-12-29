# DemographyBasic 0.1.18 (2026-12-29)

## Nuevas funciones

* `DemBas_qx_intervalo()`: probabilidad de morir en un intervalo de `n`
  años a partir de la tasa (Chiodo, lineal o binomial).
* `DemBas_edad_mediana_defuncion()`: edad mediana a la defunción por
  interpolación en los supervivientes.

# DemographyBasic 0.1.17 (2026-12-28)

## Nuevas funciones

* `DemBas_lexis_ggplot2()`: esquema vacio de un diagrama de Lexis con
  ggplot2 (periodo sombreado, rejilla de edad y diagonales de cohorte, una
  resaltada), sin dependencia de LexisPlotR. Complementa a
  `DemBas_lexis_valores()` para situar stocks, flujos y cohortes antes de
  construir tasas. Portada desde el artefacto de Lexis de DemografiaApp.

# DemographyBasic 0.1.16 (2026-12-23)

## Nuevas funciones

* `DemBas_lexis_valores()`: diagramas de Lexis con valores en los dos
  triángulos de cada cuadrado,
  con opciones de superficie sombreada, pasillo transversal/longitudinal
  y cohorte resaltada. Usa LexisPlotR + ggplot2 + patchwork (Suggests).
* `DemBas_diagrama_ternario()`: estructuras por grandes grupos de edad
  (0-14, 15-64, 65+) en diagrama triangular, con trayectorias opcionales.
* `DemBas_matriz_migracion()`: saldos migratorios (emigrantes,
  inmigrantes, neto, intercambio, efectividad) y mapa de calor de una
  matriz origen-destino.
* `DemBas_estandarizacion()`: tasas estandarizadas por los métodos
  directo e indirecto (SMR), con tabla de defunciones esperadas.
* `DemBas_proyecta_componentes()`: proyección por el método de
  cohortes-componentes (fecundidad x supervivencia x migración neta),
  con pasos de 1 o 5 años.
* `DemBas_presentadf_tinytable()` y
  `DemBas_presentadf_modelo01_tinytable()`: variantes de las funciones
  de presentación de tablas basadas en el paquete `tinytable` (Suggests),
  compatibles con Quarto en HTML, Typst y LaTeX, donde kableExtra no
  tiene salida Typst.

# DemographyBasic 0.1.15 (2026-12-20)

## Cambios de dependencias

* `pxR` ya no es dependencia del paquete: la lectura de ficheros `.px`
  (INE/IECA) está implementada internamente en `R/pxR2.R`
  (`read_px()`, `DemBas_read_px()`, `DemBas_import_px_INE/IECA()`, y el
  método S3 `as.data.frame.px` vendorizado, sin el que la conversión a
  data.frame fallaba fuera de pxR),
  sin llamadas a funciones de pxR en el resto del código. Se retira de
  `Depends:` y del chequeo en `.onLoad` (`R/zzz.R`). Quien use
  directamente funciones de pxR (p. ej. `readPx()`) en su propio código
  debe instalar pxR por separado. Verificado con ficheros `.px`
  reales de INE e IECA sin cargar pxR.
* Se añade la nota de licencia junto al código derivado de pxR en
  `R/pxR2.R` (pxR es GPL-3): consérvala al redistribuir el paquete.
* `R CMD check` limpio de WARNINGs en CI: los caracteres no-ASCII de las
  cadenas de código (etiquetas «Población», «continúa», el ✓ del mensaje
  de arranque) pasan a escapes `\uXXXX`; se declaran los `importFrom`
  que faltaban (dplyr/ggplot2/knitr/kableExtra/stringr/forcats/tibble/
  utils/legendry), se registran las variables de evaluación no estándar
  con `globalVariables()`, `ggh4x` y `glue` salen de `Imports:` (sin uso)
  y `_pkgdown.yml` entra en `.Rbuildignore`.

# DemographyBasic 0.1.14 (2026-12-20)

## Correcciones

* `DemBas_dem_EdadMedia_t()` devolvía la edad media **dividida entre 1.000**
  (un `/1000` erróneo en el numerador). Ahora devuelve la media ponderada
  correcta, con independencia de la escala (por 1 o por 1.000) de las tasas.
  **Atención:** si tu código compensaba el error multiplicando por 1.000,
  quita esa corrección al actualizar.
* Se añade validación de longitudes en `DemBas_dem_TasaEspecifica_t()` y en
  `DemBas_dem_EdadMedia_t()` (antes R reciclaba vectores en silencio) y se
  rechaza el denominador cero en la edad media.
* Documentada en `DemBas_dem_ISinteticoCoyuntural_t()` la escala exigida
  (tasas por 1, no por 1.000): pasarle la salida de `TasaEspecifica_t()`
  sin dividir entre 1.000 multiplica el ISF por 1.000.

## Tests

* Se estrena la suite `tests/testthat/` con valores de referencia de los
  ejercicios de Vinuesa y Puga (tasas, ISF, edad media, generaciones,
  tabla de vida abreviada).

# DemographyBasic 0.1.13

* Última versión previa a esta reanudación del mantenimiento: cálculo de
  tablas de vida (completas y abreviadas), tasas brutas/generales/
  específicas, pirámides de población, lectura de ficheros `.px`
  (INE/IECA) y presentación de tablas.
