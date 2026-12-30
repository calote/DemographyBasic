# Probabilidad de morir en un intervalo a partir de la tasa de mortalidad

Convierte la tasa central de mortalidad de un intervalo de \`n\` años en
la probabilidad de morir dentro de él. A diferencia de \[f_tba_nqx()\],
admite una sola tasa y no trata el último valor como intervalo abierto.

## Usage

``` r
DemBas_qx_intervalo(mx, n, metodo = c("chiodo", "lineal", "binomial"))
```

## Arguments

- mx:

  Vector numérico con las tasas de mortalidad en tanto por uno.

- n:

  Amplitud del intervalo en años.

- metodo:

  \`"chiodo"\`: \\q = nm / (1 + (n-1)m)\\; \`"lineal"\` (defunciones a
  mitad del intervalo): \\q = 2nm / (2 + nm)\\; \`"binomial"\` (tasa
  anual constante): \\q = 1 - (1-m)^n\\.

## Value

Vector numérico de probabilidades, de la longitud de \`mx\`.

## Examples

``` r
DemBas_qx_intervalo(0.002, n = 4)
#> [1] 0.007952286
DemBas_qx_intervalo(0.002, n = 4, metodo = "binomial")
#> [1] 0.007976032
```
