# Changelog

## DemographyBasic 0.1.21 (2026-12-30)

### Cambios

- [`DemBas_piramide_ggplot2()`](https://DemographyBasic.github.io/reference/DemBas_piramide_ggplot2.md)
  y
  [`DemBas_piramide_superpuestas_ggplot2()`](https://DemographyBasic.github.io/reference/DemBas_piramide_superpuestas_ggplot2.md):
  el paso por defecto de los ticks de porcentaje (`porc.X.by`) pasa de
  0.2 a 0.5, y
  [`DemBas_piramides_enfrentadas_ggplot2()`](https://DemographyBasic.github.io/reference/DemBas_piramides_enfrentadas_ggplot2.md)
  acepta `porc.X.ini`/`porc.X.by` (por defecto 1, solo porcentajes
  enteros): antes las etiquetas del eje se apelotonaban («0.2% 0.4% …»)
  y ahora se muestran entre 7 y 13 valores legibles.

## DemographyBasic 0.1.20 (2026-12-30)

### Nuevas funciones

- **Ámbitos en tablas PC-Axis:**
  [`DemBas_ambitos_px()`](https://DemographyBasic.github.io/reference/DemBas_ambitos_px.md)
  lista los ámbitos (España, CCAA o provincias) de un data.frame leído
  con
  [`DemBas_read_px()`](https://DemographyBasic.github.io/reference/DemBas_read_px.md),
  y
  [`DemBas_resuelve_ambito_px()`](https://DemographyBasic.github.io/reference/DemBas_resuelve_ambito_px.md)
  resuelve un ámbito por nombre (sin acentos ni mayúsculas), código de
  dos dígitos o etiqueta completa (`"01 Andalucía"`), devolviendo
  nombre, código y etiqueta exacta para filtrar.
- **Datos de pirámide desde la ECP:**
  [`DemBas_datos_piramide_px()`](https://DemographyBasic.github.io/reference/DemBas_datos_piramide_px.md)
  prepara el formato `Edad`/`Sexo`/`Poblacion`/`Caso` para
  [`DemBas_piramide_ggplot2()`](https://DemographyBasic.github.io/reference/DemBas_piramide_ggplot2.md)
  y
  [`DemBas_piramides_enfrentadas_ggplot2()`](https://DemographyBasic.github.io/reference/DemBas_piramides_enfrentadas_ggplot2.md)
  desde una tabla 59238/56945 ya leída (grupos quinquenales con
  [`DemBas_anade_GEdad5()`](https://DemographyBasic.github.io/reference/DemBas_anade_GEdad5.md)),
  y
  [`DemBas_datos_piramide_ine()`](https://DemographyBasic.github.io/reference/DemBas_datos_piramide_ine.md)
  lo hace descargando la tabla del INE en un paso. Sustituyen en el
  alumnado a los ayudantes equivalentes de DemografiaApp.

## DemographyBasic 0.1.19 (2026-12-30)

Nuevas familias de procedimientos detectadas al resolver los 34
ejercicios literales de los apuntes de Demografía (US) incorporados a
DemografiaApp 0.1.3.

### Nuevas funciones

- **Nupcialidad:**
  [`DemBas_pob_media_t()`](https://DemographyBasic.github.io/reference/DemBas_pob_media_t.md),
  [`DemBas_dem_TBNup_t()`](https://DemographyBasic.github.io/reference/DemBas_dem_TBNup_t.md),
  [`DemBas_dem_TGNup_t()`](https://DemographyBasic.github.io/reference/DemBas_dem_TGNup_t.md),
  [`DemBas_dem_TENup_t()`](https://DemographyBasic.github.io/reference/DemBas_dem_TENup_t.md),
  [`DemBas_dem_ISNup_t()`](https://DemographyBasic.github.io/reference/DemBas_dem_ISNup_t.md),
  [`DemBas_dem_EdadMedia_abiertos_t()`](https://DemographyBasic.github.io/reference/DemBas_dem_EdadMedia_abiertos_t.md)
  y
  [`DemBas_dem_EMNup_solt_t()`](https://DemographyBasic.github.io/reference/DemBas_dem_EMNup_solt_t.md).
- **Reproducción:**
  [`DemBas_dem_SexRatioNacimiento_t()`](https://DemographyBasic.github.io/reference/DemBas_dem_SexRatioNacimiento_t.md),
  [`DemBas_dem_TasaBrutaReproduccion_t()`](https://DemographyBasic.github.io/reference/DemBas_dem_TasaBrutaReproduccion_t.md)
  y
  [`DemBas_dem_TasaNetaReproduccion_t()`](https://DemographyBasic.github.io/reference/DemBas_dem_TasaNetaReproduccion_t.md).
- **Migraciones:**
  [`DemBas_saldo_migratorio()`](https://DemographyBasic.github.io/reference/DemBas_saldo_migratorio.md),
  [`DemBas_indice_aloctonia()`](https://DemographyBasic.github.io/reference/DemBas_indice_aloctonia.md),
  [`DemBas_tasas_migracion_supervivencia()`](https://DemographyBasic.github.io/reference/DemBas_tasas_migracion_supervivencia.md),
  [`DemBas_indicadores_matriz_migracion()`](https://DemographyBasic.github.io/reference/DemBas_indicadores_matriz_migracion.md)
  y
  [`DemBas_tabla_migracion_abreviada()`](https://DemographyBasic.github.io/reference/DemBas_tabla_migracion_abreviada.md).
- **Crecimiento de la población:**
  [`DemBas_descomposicion_crecimiento()`](https://DemographyBasic.github.io/reference/DemBas_descomposicion_crecimiento.md)
  (no confundir con
  [`DemBas_decomposicion_arriaga()`](https://DemographyBasic.github.io/reference/DemBas_decomposicion_arriaga.md)),
  [`DemBas_ecuacion_compensatoria()`](https://DemographyBasic.github.io/reference/DemBas_ecuacion_compensatoria.md),
  [`DemBas_tasa_crecimiento()`](https://DemographyBasic.github.io/reference/DemBas_tasa_crecimiento.md),
  [`DemBas_tiempo_duplicacion()`](https://DemographyBasic.github.io/reference/DemBas_tiempo_duplicacion.md),
  [`DemBas_proyeccion_tasas_brutas()`](https://DemographyBasic.github.io/reference/DemBas_proyeccion_tasas_brutas.md)
  y
  [`DemBas_proyecta_modelos()`](https://DemographyBasic.github.io/reference/DemBas_proyecta_modelos.md).
- **Cálculo sobre el diagrama de Lexis:**
  [`DemBas_balance_cohorte()`](https://DemographyBasic.github.io/reference/DemBas_balance_cohorte.md),
  [`DemBas_tasas_lexis()`](https://DemographyBasic.github.io/reference/DemBas_tasas_lexis.md),
  [`DemBas_tasa_especifica_lexis()`](https://DemographyBasic.github.io/reference/DemBas_tasa_especifica_lexis.md),
  [`DemBas_tipo_observacion()`](https://DemographyBasic.github.io/reference/DemBas_tipo_observacion.md),
  [`DemBas_tipo_cociente()`](https://DemographyBasic.github.io/reference/DemBas_tipo_cociente.md),
  [`DemBas_edad_fecha()`](https://DemographyBasic.github.io/reference/DemBas_edad_fecha.md)
  y
  [`DemBas_variacion_grupo_65mas()`](https://DemographyBasic.github.io/reference/DemBas_variacion_grupo_65mas.md).
- **Utilidades:**
  [`DemBas_tasas_mortalidad_infantil()`](https://DemographyBasic.github.io/reference/DemBas_tasas_mortalidad_infantil.md),
  [`DemBas_sobremortalidad()`](https://DemographyBasic.github.io/reference/DemBas_sobremortalidad.md),
  [`DemBas_cruce_tasa()`](https://DemographyBasic.github.io/reference/DemBas_cruce_tasa.md),
  [`DemBas_edad_mediana_grupos()`](https://DemographyBasic.github.io/reference/DemBas_edad_mediana_grupos.md),
  [`DemBas_cociente_localizacion()`](https://DemographyBasic.github.io/reference/DemBas_cociente_localizacion.md),
  [`DemBas_tipologia_ramas()`](https://DemographyBasic.github.io/reference/DemBas_tipologia_ramas.md),
  [`DemBas_completar_celda_tba()`](https://DemographyBasic.github.io/reference/DemBas_completar_celda_tba.md)
  y
  [`DemBas_tablavida_completa_tramo()`](https://DemographyBasic.github.io/reference/DemBas_tablavida_completa_tramo.md).

### Cambios y correcciones

- [`DemBas_v_generaciones()`](https://DemographyBasic.github.io/reference/DemBas_v_generaciones.md)
  ahora empareja `Ano_ref` con cada elemento de `x` cuando se pasa un
  vector de fechas (antes devolvía siempre la primera).
- [`DemBas_dem_ISinteticoCoyuntural_t()`](https://DemographyBasic.github.io/reference/DemBas_dem_ISinteticoCoyuntural_t.md)
  admite `tasas_en = "por1000"` para evitar dividir manualmente la
  salida de
  [`DemBas_dem_TasaEspecifica_t()`](https://DemographyBasic.github.io/reference/DemBas_dem_TasaEspecifica_t.md).
- [`f_tb_qx()`](https://DemographyBasic.github.io/reference/f_tb_qx.md),
  [`f_tb_Lx()`](https://DemographyBasic.github.io/reference/f_tb_qx.md),
  [`DemBas_tablavida_completa()`](https://DemographyBasic.github.io/reference/DemBas_tablavida_completa.md)
  y
  [`DemBas_tablavida_completa_calculadora()`](https://DemographyBasic.github.io/reference/DemBas_tablavida_completa_calculadora.md)
  admiten `ultima_abierta = FALSE` para no forzar `q_ult = 1` ni
  `L_ult = l_ult / Mx_ult` en tramos no cerrados o series de edades
  simples (por defecto TRUE, retrocompatible).
- [`DemBas_estandarizacion()`](https://DemographyBasic.github.io/reference/DemBas_estandarizacion.md)
  permite `tbm_tipo` (imponer la TBM conocida del modelo en el método
  indirecto), `def_obs_total` (total de defunciones observadas sin
  desagregar) y omite `tasa_tipo` en el método directo.
- **Atención:**
  [`DemBas_proyeccion_lineal()`](https://DemographyBasic.github.io/reference/DemBas_proyeccion_lineal.md)
  reserva `"geometrico"` para `P0 (1+r)^t` e implementa `"exponencial"`
  como `P0 e^{rt}`; añade `"logistico"` (con `K`, `t0`), admite totales
  agregados sin columnas `edad`/`sexo` y horizontes fraccionarios. El
  código que antes usaba `"exponencial"` para crecimiento geométrico
  debe pasar a `"geometrico"`.

### Tests

- Seis nuevos ficheros de tests (`test-nupcialidad.R`,
  `test-reproduccion.R`, `test-migracion-indicadores.R`,
  `test-crecimiento.R`, `test-lexis-calculo.R` y
  `test-utilidades-demograficas.R`) con valores de referencia de los
  ejercicios de los apuntes. Suite: 584 aserciones, 0 fallos.

## DemographyBasic 0.1.18 (2026-12-29)

### Nuevas funciones

- [`DemBas_qx_intervalo()`](https://DemographyBasic.github.io/reference/DemBas_qx_intervalo.md):
  probabilidad de morir en un intervalo de `n` años a partir de la tasa
  (Chiodo, lineal o binomial).
- [`DemBas_edad_mediana_defuncion()`](https://DemographyBasic.github.io/reference/DemBas_edad_mediana_defuncion.md):
  edad mediana a la defunción por interpolación en los supervivientes.

## DemographyBasic 0.1.17 (2026-12-28)

### Nuevas funciones

- [`DemBas_lexis_ggplot2()`](https://DemographyBasic.github.io/reference/DemBas_lexis_ggplot2.md):
  esquema vacio de un diagrama de Lexis con ggplot2 (periodo sombreado,
  rejilla de edad y diagonales de cohorte, una resaltada), sin
  dependencia de LexisPlotR. Complementa a
  [`DemBas_lexis_valores()`](https://DemographyBasic.github.io/reference/DemBas_lexis_valores.md)
  para situar stocks, flujos y cohortes antes de construir tasas.
  Portada desde el artefacto de Lexis de DemografiaApp.

## DemographyBasic 0.1.16 (2026-12-23)

### Nuevas funciones

- [`DemBas_lexis_valores()`](https://DemographyBasic.github.io/reference/DemBas_lexis_valores.md):
  diagramas de Lexis con valores en los dos triángulos de cada cuadrado,
  con opciones de superficie sombreada, pasillo transversal/longitudinal
  y cohorte resaltada. Usa LexisPlotR + ggplot2 + patchwork (Suggests).
- [`DemBas_diagrama_ternario()`](https://DemographyBasic.github.io/reference/DemBas_diagrama_ternario.md):
  estructuras por grandes grupos de edad (0-14, 15-64, 65+) en diagrama
  triangular, con trayectorias opcionales.
- [`DemBas_matriz_migracion()`](https://DemographyBasic.github.io/reference/DemBas_matriz_migracion.md):
  saldos migratorios (emigrantes, inmigrantes, neto, intercambio,
  efectividad) y mapa de calor de una matriz origen-destino.
- [`DemBas_estandarizacion()`](https://DemographyBasic.github.io/reference/DemBas_estandarizacion.md):
  tasas estandarizadas por los métodos directo e indirecto (SMR), con
  tabla de defunciones esperadas.
- [`DemBas_proyecta_componentes()`](https://DemographyBasic.github.io/reference/DemBas_proyecta_componentes.md):
  proyección por el método de cohortes-componentes (fecundidad x
  supervivencia x migración neta), con pasos de 1 o 5 años.
- [`DemBas_presentadf_tinytable()`](https://DemographyBasic.github.io/reference/DemBas_presentadf_tinytable.md)
  y
  [`DemBas_presentadf_modelo01_tinytable()`](https://DemographyBasic.github.io/reference/DemBas_presentadf_modelo01_tinytable.md):
  variantes de las funciones de presentación de tablas basadas en el
  paquete `tinytable` (Suggests), compatibles con Quarto en HTML, Typst
  y LaTeX, donde kableExtra no tiene salida Typst.

## DemographyBasic 0.1.15 (2026-12-20)

### Cambios de dependencias

- `pxR` ya no es dependencia del paquete: la lectura de ficheros `.px`
  (INE/IECA) está implementada internamente en `R/pxR2.R` (`read_px()`,
  [`DemBas_read_px()`](https://DemographyBasic.github.io/reference/DemBas_read_px.md),
  `DemBas_import_px_INE/IECA()`, y el método S3 `as.data.frame.px`
  vendorizado, sin el que la conversión a data.frame fallaba fuera de
  pxR), sin llamadas a funciones de pxR en el resto del código. Se
  retira de `Depends:` y del chequeo en `.onLoad` (`R/zzz.R`). Quien use
  directamente funciones de pxR (p. ej. `readPx()`) en su propio código
  debe instalar pxR por separado. Verificado con ficheros `.px` reales
  de INE e IECA sin cargar pxR.
- Se añade la nota de licencia junto al código derivado de pxR en
  `R/pxR2.R` (pxR es GPL-3): consérvala al redistribuir el paquete.
- `R CMD check` limpio de WARNINGs en CI: los caracteres no-ASCII de las
  cadenas de código (etiquetas «Población», «continúa», el ✓ del mensaje
  de arranque) pasan a escapes `\uXXXX`; se declaran los `importFrom`
  que faltaban (dplyr/ggplot2/knitr/kableExtra/stringr/forcats/tibble/
  utils/legendry), se registran las variables de evaluación no estándar
  con
  [`globalVariables()`](https://rdrr.io/r/utils/globalVariables.html),
  `ggh4x` y `glue` salen de `Imports:` (sin uso) y `_pkgdown.yml` entra
  en `.Rbuildignore`.

## DemographyBasic 0.1.14 (2026-12-20)

### Correcciones

- [`DemBas_dem_EdadMedia_t()`](https://DemographyBasic.github.io/reference/DemBas_dem_EdadMedia_t.md)
  devolvía la edad media **dividida entre 1.000** (un `/1000` erróneo en
  el numerador). Ahora devuelve la media ponderada correcta, con
  independencia de la escala (por 1 o por 1.000) de las tasas.
  **Atención:** si tu código compensaba el error multiplicando por
  1.000, quita esa corrección al actualizar.
- Se añade validación de longitudes en
  [`DemBas_dem_TasaEspecifica_t()`](https://DemographyBasic.github.io/reference/DemBas_dem_TasaEspecifica_t.md)
  y en
  [`DemBas_dem_EdadMedia_t()`](https://DemographyBasic.github.io/reference/DemBas_dem_EdadMedia_t.md)
  (antes R reciclaba vectores en silencio) y se rechaza el denominador
  cero en la edad media.
- Documentada en
  [`DemBas_dem_ISinteticoCoyuntural_t()`](https://DemographyBasic.github.io/reference/DemBas_dem_ISinteticoCoyuntural_t.md)
  la escala exigida (tasas por 1, no por 1.000): pasarle la salida de
  `TasaEspecifica_t()` sin dividir entre 1.000 multiplica el ISF por
  1.000.

### Tests

- Se estrena la suite `tests/testthat/` con valores de referencia de los
  ejercicios de Vinuesa y Puga (tasas, ISF, edad media, generaciones,
  tabla de vida abreviada).

## DemographyBasic 0.1.13

- Última versión previa a esta reanudación del mantenimiento: cálculo de
  tablas de vida (completas y abreviadas), tasas brutas/generales/
  específicas, pirámides de población, lectura de ficheros `.px`
  (INE/IECA) y presentación de tablas.
