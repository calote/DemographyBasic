# Proyección con tasas brutas constantes

Proyecta la población aplicando una tasa neta anual constante derivada
de la tasa bruta de natalidad (\`TBN\`), la tasa bruta de mortalidad
(\`TBM\`) y la tasa bruta de migración neta (\`sm\`): \`r = (TBN - TBM +
sm) / 1000\` cuando \`por_mil = TRUE\` (tasas en tantos por mil), o \`r
= TBN - TBM + sm\` cuando \`por_mil = FALSE\` (tanto por uno).

- \`base = "anual"\`:

  \`P(t+1) = P(t) \* (1 + r)\`, aplicando las tasas sobre la población
  de cada año (equivalente al modelo geométrico).

- \`base = "inicial"\`:

  \`P(t) = P0 \* (1 + r)^t\`, referida siempre a la población inicial.

La fila \`ano = 0\` contiene \`P0\` y las filas \`1:anos\` las
proyecciones. La columna \`tasa\` repite la tasa neta de crecimiento
anual en la misma escala que las entradas (por mil si \`por_mil =
TRUE\`, tanto por uno en caso contrario).

## Usage

``` r
DemBas_proyeccion_tasas_brutas(
  P0,
  TBN = 0,
  TBM = 0,
  sm = 0,
  anos = 5,
  base = c("anual", "inicial"),
  por_mil = TRUE
)
```

## Arguments

- P0:

  Población inicial (escalar numérico positivo).

- TBN:

  Tasa bruta de natalidad anual (escalar numérico).

- TBM:

  Tasa bruta de mortalidad anual (escalar numérico).

- sm:

  Tasa bruta de migración neta anual (escalar numérico).

- anos:

  Número entero no negativo de años a proyectar.

- base:

  Base de aplicación de las tasas: \`"anual"\` (defecto) o
  \`"inicial"\`.

- por_mil:

  Lógico: si \`TRUE\` (defecto), \`TBN\`, \`TBM\` y \`sm\` se
  interpretan en tantos por mil y se dividen entre 1000.

## Value

\`data.frame\` con columnas \`ano\` (\`0:anos\`), \`poblacion\` y
\`tasa\`.

## Examples

``` r
# Ejercicio E8.1: tasas brutas de 2003 sobre P(1-1-2004)
DemBas_proyeccion_tasas_brutas(
  P0 = 4134192, TBN = 10.0200, TBM = 9.1838, sm = 4.6639, anos = 5)
#>   ano poblacion   tasa
#> 1   0   4134192 5.5001
#> 2   1   4156930 5.5001
#> 3   2   4179794 5.5001
#> 4   3   4202783 5.5001
#> 5   4   4225899 5.5001
#> 6   5   4249142 5.5001
```
