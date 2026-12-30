# Tabla abreviada de migración: intensidad, edad media y calendario

Construye la tabla abreviada de migración análoga a
[`DemBas_tablavida_abreviada`](https://DemographyBasic.github.io/reference/DemBas_tablavida_abreviada.md)
a partir de la población por grupo de edad (\`nPx\`) y de los migrantes
observados en el periodo (\`Mx\`), y calcula la intensidad migratoria,
la edad media a la migración y (opcionalmente) el gráfico del calendario
migratorio (E6.5, migración interautonómica en España, 2000).

## Usage

``` r
DemBas_tabla_migracion_abreviada(
  nPx,
  Mx,
  n = 5,
  l0 = 1e+05,
  edades = NULL,
  grafico = FALSE
)
```

## Arguments

- nPx:

  Vector numérico con la población en cada grupo de edad.

- Mx:

  Vector numérico con los migrantes observados en cada grupo de edad
  (misma longitud que \`nPx\`).

- n:

  Amplitud del grupo de edad en años (escalar positivo; 5 por defecto
  para grupos quinquenales).

- l0:

  Tamaño de la cohorte ficticia inicial (escalar positivo; 100000 por
  defecto).

- edades:

  Vector numérico opcional con la edad inicial de cada grupo; por
  defecto \`seq(0, by = n, length.out = length(nPx))\`.

- grafico:

  Lógico: si \`TRUE\` se añade un objeto ggplot2 con el calendario
  (\`n_ec\` frente a la edad media del grupo).

## Value

Lista con \`tabla\` (data.frame con \`grupo\`, \`edad\`, \`nPx\`,
\`Mx\`, \`m\`, \`n_ec\`, \`Sx\` y \`nMx\`), \`intensidad\` (en
porcentaje), \`edad_media\` (en años) y, si \`grafico = TRUE\`,
\`grafico\`.

## Details

Para intervalos de \`n\` años y una cohorte ficticia \`S_1 = l0\`: \`m =
Mx / nPx\`, probabilidad acumulada de migrar en el intervalo para quien
aún no ha migrado \`n_ec = n \* m / (1 + (n/2) \* m)\`, migrantes
teóricos \`nMx = Sx \* n_ec\` y supervivientes sin migrar \\S\_{x+n} =
S_x - nM_x\\. La \*\*intensidad migratoria\*\* (porcentaje de la cohorte
que migraría alguna vez bajo los patrones observados) es \`100 \*
sum(nMx) / l0\` (equivalente a \`sum(nMx) / (l0 / 100)\`, y a \`sum(nMx)
/ 1000\` con la cohorte habitual \`l0 = 100000\`) y la \*\*edad media a
la migración\*\* es \`sum((edades + n/2) \* nMx) / sum(nMx)\`.

## Examples

``` r
#Espana 2000 (E6.5), tres primeros grupos quinquenales
nP <- c(1920886, 1903923, 2100711)
M <- c(17938, 22747, 18538)
r <- DemBas_tabla_migracion_abreviada(nP, M)
r$tabla
#>   grupo edad     nPx    Mx           m       n_ec        Sx      nMx
#> 1   0-4    0 1920886 17938 0.009338399 0.04562679 100000.00 4562.679
#> 2   5-9    5 1903923 22747 0.011947437 0.05800467  95437.32 5535.810
#> 3 10-14   10 2100711 18538 0.008824631 0.04317074  89901.51 3881.115
r$intensidad
#> [1] 13.9796
r$edad_media
#> [1] 7.256229
```
