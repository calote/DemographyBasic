# Tiempo de duplicación de la población

Número de años necesarios para que una población se duplique a una tasa
anual constante \`r\`, según el modelo:

- \`"exponencial"\`:

  \`log(2) / r\` (de \`2 = exp(r \* n)\`).

- \`"geometrico"\`:

  \`log(2) / log(1 + r)\` (de \`2 = (1 + r)^n\`).

- \`"aditivo"\`:

  \`1 / r\` (de \`2 = 1 + r \* n\`).

Vectorial en \`r\`.

## Usage

``` r
DemBas_tiempo_duplicacion(
  r,
  metodo = c("exponencial", "geometrico", "aditivo")
)
```

## Arguments

- r:

  Vector numérico con la tasa anual de crecimiento; todos sus valores
  deben ser estrictamente positivos (lo que garantiza \`1 + r \> 0\`).

- metodo:

  Modelo de crecimiento: \`"exponencial"\` (defecto), \`"geometrico"\` o
  \`"aditivo"\`.

## Value

Vector numérico con los años hasta duplicar la población.

## Examples

``` r
# Ejercicio E8.2: tiempos de duplicación con las tasas del cuadro
DemBas_tiempo_duplicacion(0.036, metodo = "aditivo")
#> [1] 27.77778
DemBas_tiempo_duplicacion(0.029, metodo = "geometrico")
#> [1] 24.24655
DemBas_tiempo_duplicacion(0.028, metodo = "exponencial")
#> [1] 24.75526
```
