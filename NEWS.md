# DemographyBasic 0.1.21 (2026-12-30)

## Cambios

* `DemBas_piramide_ggplot2()` y `DemBas_piramide_superpuestas_ggplot2()`:
  el paso por defecto de los ticks de porcentaje (`porc.X.by`) pasa de
  0.2 a 0.5, y `DemBas_piramides_enfrentadas_ggplot2()` acepta
  `porc.X.ini`/`porc.X.by` (por defecto 1, solo porcentajes enteros):
  antes las etiquetas del eje se apelotonaban («0.2% 0.4% …») y ahora
  se muestran entre 7 y 13 valores legibles.

# DemographyBasic 0.1.20 (2026-12-30)

## Nuevas funciones

* **Ámbitos en tablas PC-Axis:** `DemBas_ambitos_px()` lista los ámbitos
  (España, CCAA o provincias) de un data.frame leído con
  `DemBas_read_px()`, y `DemBas_resuelve_ambito_px()` resuelve un ámbito
  por nombre (sin acentos ni mayúsculas), código de dos dígitos o
  etiqueta completa (`"01 Andalucía"`), devolviendo nombre, código y
  etiqueta exacta para filtrar.
* **Datos de pirámide desde la ECP:** `DemBas_datos_piramide_px()`
  prepara el formato `Edad`/`Sexo`/`Poblacion`/`Caso` para
  `DemBas_piramide_ggplot2()` y `DemBas_piramides_enfrentadas_ggplot2()`
  desde una tabla 59238/56945 ya leída (grupos quinquenales con
  `DemBas_anade_GEdad5()`), y `DemBas_datos_piramide_ine()` lo hace
  descargando la tabla del INE en un paso. Sustituyen en el alumnado a
  los ayudantes equivalentes de DemografiaApp.

# DemographyBasic 0.1.19 (2026-12-30)

Nuevas familias de procedimientos detectadas al resolver los 34 ejercicios literales
de los apuntes de Demografía (US) incorporados a DemografiaApp 0.1.3.

## Nuevas funciones

* **Nupcialidad:** `DemBas_pob_media_t()`, `DemBas_dem_TBNup_t()`,
  `DemBas_dem_TGNup_t()`, `DemBas_dem_TENup_t()`, `DemBas_dem_ISNup_t()`,
  `DemBas_dem_EdadMedia_abiertos_t()` y `DemBas_dem_EMNup_solt_t()`.
* **Reproducción:** `DemBas_dem_SexRatioNacimiento_t()`,
  `DemBas_dem_TasaBrutaReproduccion_t()` y
  `DemBas_dem_TasaNetaReproduccion_t()`.
* **Migraciones:** `DemBas_saldo_migratorio()`, `DemBas_indice_aloctonia()`,
  `DemBas_tasas_migracion_supervivencia()`,
  `DemBas_indicadores_matriz_migracion()` y
  `DemBas_tabla_migracion_abreviada()`.
* **Crecimiento de la población:** `DemBas_descomposicion_crecimiento()`
  (no confundir con `DemBas_decomposicion_arriaga()`),
  `DemBas_ecuacion_compensatoria()`, `DemBas_tasa_crecimiento()`,
  `DemBas_tiempo_duplicacion()`, `DemBas_proyeccion_tasas_brutas()` y
  `DemBas_proyecta_modelos()`.
* **Cálculo sobre el diagrama de Lexis:** `DemBas_balance_cohorte()`,
  `DemBas_tasas_lexis()`, `DemBas_tasa_especifica_lexis()`,
  `DemBas_tipo_observacion()`, `DemBas_tipo_cociente()`,
  `DemBas_edad_fecha()` y `DemBas_variacion_grupo_65mas()`.
* **Utilidades:** `DemBas_tasas_mortalidad_infantil()`,
  `DemBas_sobremortalidad()`, `DemBas_cruce_tasa()`,
  `DemBas_edad_mediana_grupos()`, `DemBas_cociente_localizacion()`,
  `DemBas_tipologia_ramas()`, `DemBas_completar_celda_tba()` y
  `DemBas_tablavida_completa_tramo()`.

## Cambios y correcciones

* `DemBas_v_generaciones()` ahora empareja `Ano_ref` con cada elemento de `x`
  cuando se pasa un vector de fechas (antes devolvía siempre la primera).
* `DemBas_dem_ISinteticoCoyuntural_t()` admite `tasas_en = "por1000"` para
  evitar dividir manualmente la salida de `DemBas_dem_TasaEspecifica_t()`.
* `f_tb_qx()`, `f_tb_Lx()`, `DemBas_tablavida_completa()` y
  `DemBas_tablavida_completa_calculadora()` admiten `ultima_abierta = FALSE`
  para no forzar `q_ult = 1` ni `L_ult = l_ult / Mx_ult` en tramos no cerrados
  o series de edades simples (por defecto TRUE, retrocompatible).
* `DemBas_estandarizacion()` permite `tbm_tipo` (imponer la TBM conocida del
  modelo en el método indirecto), `def_obs_total` (total de defunciones
  observadas sin desagregar) y omite `tasa_tipo` en el método directo.
* **Atención:** `DemBas_proyeccion_lineal()` reserva `"geometrico"` para
  `P0 (1+r)^t` e implementa `"exponencial"` como `P0 e^{rt}`; añade
  `"logistico"` (con `K`, `t0`), admite totales agregados sin columnas
  `edad`/`sexo` y horizontes fraccionarios. El código que antes usaba
  `"exponencial"` para crecimiento geométrico debe pasar a `"geometrico"`.

## Tests

* Seis nuevos ficheros de tests (`test-nupcialidad.R`, `test-reproduccion.R`,
  `test-migracion-indicadores.R`, `test-crecimiento.R`, `test-lexis-calculo.R`
  y `test-utilidades-demograficas.R`) con valores de referencia de los
  ejercicios de los apuntes. Suite: 584 aserciones, 0 fallos.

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
