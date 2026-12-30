# Calcula el Indicador Sintético de Fecundidad (ISF) coyuntural

Calcula el ISF también conocido como Tasa de Fecundidad Total o número
medio de hijos por mujer. Es la suma de las tasas específicas de
fecundidad por edad (mide la fecundidad hipotética de una cohorte si
experimentara las tasas observadas en el período).

## Usage

``` r
DemBas_dem_ISinteticoCoyuntural_t(
  vTasasEspecificas_x_t,
  amplitud_intEdad = 1,
  tasas_en = c("por1", "por1000")
)
```

## Arguments

- vTasasEspecificas_x_t:

  Vector numérico con las tasas específicas por grupo de edad. Deben
  estar expresadas en tasas por 1 (no por 1000). Ojo: si las tasas
  vienen por 1000 (p. ej. la salida de
  \`DemBas_dem_TasaEspecifica_t()\`), hay que dividirlas entre 1000
  antes de llamar a esta función, o el resultado saldrá multiplicado por
  1000.

- amplitud_intEdad:

  Valor numérico con la amplitud del intervalo de grupos de Edad (por
  defecto, es 1 para edades simples, pero si las tasas son para grupos
  quinquenales, se debe usar 5).

- tasas_en:

  \`"por1"\` (por defecto) si las tasas están expresadas en tanto por
  uno, o \`"por1000"\` si vienen por cada 1.000 (p. ej. la salida
  directa de \[DemBas_dem_TasaEspecifica_t()\]), en cuyo caso se dividen
  entre 1.000 antes de sumar.

## Value

Valor numérico con el número medio de sucesos por individuo.

## Examples

``` r
# ISF a partir de tasas específicas de fecundidad
tasas_fecundidad <- c(0.001, 0.005, 0.015, 0.025, 0.035, 0.040,
                      0.030, 0.015, 0.005, 0.001)
isf <- DemBas_dem_ISinteticoCoyuntural_t(tasas_fecundidad, amplitud_intEdad = 5)
isf
#> [1] 0.86
DemBas_dem_ISinteticoCoyuntural_t(tasas_fecundidad * 1000, 5,
                                  tasas_en = "por1000")
#> [1] 0.86
```
