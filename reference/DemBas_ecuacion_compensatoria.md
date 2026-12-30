# Ecuación compensatoria de la población

Calcula la población estimada a partir de una población inicial y sus
componentes (ecuación de equilibrio o compensatoria): \`P_calculada =
P0 + N - D + I - E\`, o bien \`P_calculada = P0 + N - D + SM\` si se
facilita directamente el saldo migratorio \`SM\`.

Si se proporciona \`P_censo\`, devuelve además el contraste censal
\`contraste = P_censo - P_calculada\` (negativo cuando el censo registra
menos población de la estimada) y la tasa de subenumeración, en
porcentaje, \`(P_calculada - P_censo) / P_calculada \* 100\`.

## Usage

``` r
DemBas_ecuacion_compensatoria(
  P0,
  N = 0,
  D = 0,
  I = NULL,
  E = NULL,
  SM = NULL,
  P_censo = NULL
)
```

## Arguments

- P0:

  Población inicial (escalar numérico positivo o no negativo).

- N:

  Nacimientos del período (escalar numérico, por defecto \`0\`).

- D:

  Defunciones del período (escalar numérico, por defecto \`0\`).

- I:

  Inmigrantes del período. No se puede combinar con \`SM\`.

- E:

  Emigrantes del período. No se puede combinar con \`SM\`.

- SM:

  Saldo migratorio del período (\`I - E\`). Alternativa a \`I\`/\`E\`;
  si se da, se ignoran \`I\` y \`E\` (de hecho, no pueden
  suministrarse).

- P_censo:

  Población censal observada al final del período, para contrastar la
  estimación. Si es \`NULL\`, \`contraste\` y \`subenumeracion_pct\`
  valen \`NA_real\_\`.

## Value

Lista con \`P_calculada\`, \`contraste\` y \`subenumeracion_pct\`.

## Examples

``` r
# Ejercicio E8.2 (apuntes Tema 8): contraste del censo de 1984
DemBas_ecuacion_compensatoria(
  P0 = 1902093, N = 663910, D = 96018, SM = 50000, P_censo = 2389939)
#> $P_calculada
#> [1] 2519985
#> 
#> $contraste
#> [1] -130046
#> 
#> $subenumeracion_pct
#> [1] 5.160586
#> 
```
