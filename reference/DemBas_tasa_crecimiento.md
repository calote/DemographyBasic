# Tasa de crecimiento poblacional (inversa de los modelos)

Inversa de los modelos de crecimiento: dada la población inicial \`P0\`,
la final \`P1\` y el número de años \`n\`, calcula la tasa anual de
crecimiento según el modelo elegido:

- \`"aditivo"\`:

  \`(P1 - P0) / (P0 \* n)\` (crecimiento lineal).

- \`"geometrico"\`:

  \`(P1 / P0)^(1 / n) - 1\` (crecimiento compuesto anual).

- \`"exponencial"\`:

  \`log(P1 / P0) / n\` (crecimiento continuo).

Es vectorial en \`P1\` y \`P0\` (con reciclado de longitud 1).

## Usage

``` r
DemBas_tasa_crecimiento(
  P1,
  P0,
  n = 1,
  metodo = c("geometrico", "exponencial", "aditivo")
)
```

## Arguments

- P1:

  Vector numérico con la población final (positiva).

- P0:

  Vector numérico con la población inicial (positiva).

- n:

  Número positivo de años transcurridos (escalar).

- metodo:

  Modelo de crecimiento: \`"geometrico"\` (defecto), \`"exponencial"\` o
  \`"aditivo"\`.

## Value

Vector numérico con la tasa anual de crecimiento (tanto por uno).

## Examples

``` r
# Ejercicio E8.2: tasas exactas 1984-2000
DemBas_tasa_crecimiento(3810179, 2416809, n = 16.07, metodo = "aditivo")
#> [1] 0.03587635
DemBas_tasa_crecimiento(3810179, 2416809, n = 16.07, metodo = "geometrico")
#> [1] 0.02873287
DemBas_tasa_crecimiento(3810179, 2416809, n = 16.07, metodo = "exponencial")
#> [1] 0.02832782
```
