# Descomposición del crecimiento poblacional

Descompone el crecimiento total de una población en crecimiento natural
(\`CN = N - D\`) y saldo migratorio (\`SM = I - E\`), de modo que \`CT =
CN + SM\`. Admite series anuales (un valor por período) o escalares, y
añade una fila \`Total\` con las sumas de todas las columnas numéricas
cuando se proporciona \`anios\` o hay más de un período.

\*\*Atención:\*\* esta función no debe confundirse con
\[DemBas_decomposicion_arriaga()\], que descompone la diferencia de
esperanza de vida entre dos tablas de vida por grupos de edad.

## Usage

``` r
DemBas_descomposicion_crecimiento(N, D, I, E, anios = NULL)
```

## Arguments

- N:

  Vector numérico (o escalar) con los nacimientos de cada período.

- D:

  Vector numérico (o escalar) con las defunciones de cada período.

- I:

  Vector numérico (o escalar) con los inmigrantes de cada período.

- E:

  Vector numérico (o escalar) con los emigrantes de cada período.

- anios:

  Vector opcional con las etiquetas de los períodos (por ejemplo,
  \`2000:2003\`). Debe tener longitud 1 o la misma longitud que los
  flujos. Si se suministra, se añade la fila \`Total\` incluso cuando
  solo hay un período. Si es \`NULL\`, se numeran los períodos de \`1\`
  a \`n\`.

## Value

\`data.frame\` con columnas \`anio\`, \`N\`, \`D\`, \`I\`, \`E\`,
\`CN\`, \`SM\` y \`CT\`, más una última fila \`anio = "Total"\` cuando
hay más de un período o se da \`anios\`.

## Examples

``` r
# Ejercicio E8.1 (apuntes Tema 8): período 2000-2004
DemBas_descomposicion_crecimiento(
  N = c(33069, 34901, 37853, 41198),
  D = c(36509, 36724, 37316, 37760),
  I = c(3750, 9018, 14346, 20084),
  E = c(4650, 2819, 1663, 908),
  anios = 2000:2003)
#>    anio      N      D     I     E    CN    SM    CT
#> 1  2000  33069  36509  3750  4650 -3440  -900 -4340
#> 2  2001  34901  36724  9018  2819 -1823  6199  4376
#> 3  2002  37853  37316 14346  1663   537 12683 13220
#> 4  2003  41198  37760 20084   908  3438 19176 22614
#> 5 Total 147021 148309 47198 10040 -1288 37158 35870
```
