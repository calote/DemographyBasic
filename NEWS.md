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
