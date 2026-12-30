# Tasa bruta de reproducción (o de reemplazamiento)

Número medio de hijas por mujer que llegarían a tener las mujeres de una
cohorte hipotética sometida a las tasas específicas de fecundidad
femenina del período, sin tener en cuenta la mortalidad de las madres.
Se calcula por dos vías equivalentes:

- A partir del ISF y la sex ratio al nacimiento::

  \`ISF \* sex_ratio\`, donde \`ISF\` es el índice sintético de
  fecundidad (tanto por uno) y \`sex_ratio\` la proporción de niñas
  sobre nacimientos.

- A partir de las tasas específicas femeninas (por 1000)::

  \`amplitud_intEdad \* sum(vTEFf_x_t, na.rm = TRUE) / 1000\`.

## Usage

``` r
DemBas_dem_TasaBrutaReproduccion_t(
  vTEFf_x_t,
  amplitud_intEdad = 1,
  ISF = NULL,
  sex_ratio = NULL
)
```

## Arguments

- vTEFf_x_t:

  Vector numérico con las tasas específicas de fecundidad
  correspondientes a nacimientos femeninos, expresadas por cada 1000
  mujeres de cada grupo de edad. No se requiere si se proporcionan
  \`ISF\` y \`sex_ratio\`.

- amplitud_intEdad:

  Valor numérico positivo con la amplitud (en años) de los grupos de
  edad: 1 para edades simples, 5 para grupos quinquenales. Por defecto
  1.

- ISF:

  Valor numérico opcional con el índice sintético de fecundidad (tanto
  por uno). Debe acompañarse de \`sex_ratio\`.

- sex_ratio:

  Valor numérico opcional con la proporción de niñas sobre el total de
  nacimientos (tanto por uno). Debe acompañarse de \`ISF\`.

## Value

Valor numérico único con la tasa bruta de reproducción, en hijas por
mujer (valores próximos a 1 indican reemplazamiento).

## Examples

``` r
# Australia, 1996 (grupos quinquenales)
n_ninas <- c(5988, 21807, 40278, 37227, 15359, 2470, 61)
mujeres <- c(621542, 694273, 709746, 720453, 727555, 672182, 640985)
tef_f <- 1000 * n_ninas / mujeres

# Via de tasas especificas femeninas
DemBas_dem_TasaBrutaReproduccion_t(tef_f, amplitud_intEdad = 5)
#> [1] 0.8717284

# Via de ISF y sex ratio al nacimiento
DemBas_dem_TasaBrutaReproduccion_t(
  ISF = 1.795192,
  sex_ratio = 123190 / 253668
)
#> [1] 0.8718076
```
