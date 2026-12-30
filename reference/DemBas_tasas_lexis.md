# Tasas y probabilidades en las celdas del diagrama de Lexis

Para cada celda \`(anio, edad)\` del Lexis calcula las defunciones
totales sumando los dos triangulos separados por la diagonal de cohorte,
la poblacion media entre las dos fechas y las tasas y probabilidades
derivadas:

\$\$D = def\_{sup\\izq} + def\_{inf\\der}, \quad \bar{P} =
(P\_{inicio} + P\_{fin})/2\$\$

\$\$m = f \cdot D/\bar{P}, \quad q = \frac{2 m_u}{2 + m_u}, \quad p =
1 - q\$\$

donde \`f = 1000\` si \`por_mil = TRUE\` y \`f = 1\` en caso contrario,
y \`m_u = D / P_media\` es la tasa en tanto por uno (imprescindible para
aplicar la relacion de Chiodo \`q = 2m/(2 + m)\` aunque \`m\` se
devuelva en tantos por mil). Corresponde al ejercicio E3.7 de los
apuntes: para la celda \`(80, 1999)\` con \`5950 + 5471\` defunciones y
poblaciones \`191862\` y \`191364\`, se obtiene \`m = 59,6045\` ‰, \`q =
0,057880\` y \`p = 0,942120\`.

## Usage

``` r
DemBas_tasas_lexis(datos, por_mil = TRUE)
```

## Arguments

- datos:

  Data.frame con una fila por celda y columnas \`anio\`, \`edad\`,
  \`def_sup_izq\`, \`def_inf_der\`, \`pob_inicio\` y \`pob_fin\`
  (defunciones en los dos triangulos y stocks a inicio y fin del ano, a
  la misma edad cumplida). Las columnas numericas deben ser finitas y no
  negativas, con \`pob_inicio + pob_fin \> 0\`.

- por_mil:

  Logico escalar: si \`TRUE\` (por defecto), \`m\` se expresa en tantos
  por mil (‰); si \`FALSE\`, en tanto por uno.

## Value

Tibble con las columnas de \`datos\` mas \`D\`, \`P_media\`, \`m\`,
\`q\` y \`p\` (probabilidad de morir y de sobrevivir en el intervalo de
edad).

## Examples

``` r
## E3.7 (celda edad 80, ano 1999)
d <- data.frame(anio = 1999, edad = 80,
                def_sup_izq = 5950, def_inf_der = 5471,
                pob_inicio = 191862, pob_fin = 191364)
DemBas_tasas_lexis(d)
#> # A tibble: 1 × 11
#>    anio  edad def_sup_izq def_inf_der pob_inicio pob_fin     D P_media     m
#>   <dbl> <dbl>       <dbl>       <dbl>      <dbl>   <dbl> <dbl>   <dbl> <dbl>
#> 1  1999    80        5950        5471     191862  191364 11421  191613  59.6
#> # ℹ 2 more variables: q <dbl>, p <dbl>
DemBas_tasas_lexis(d, por_mil = FALSE)
#> # A tibble: 1 × 11
#>    anio  edad def_sup_izq def_inf_der pob_inicio pob_fin     D P_media      m
#>   <dbl> <dbl>       <dbl>       <dbl>      <dbl>   <dbl> <dbl>   <dbl>  <dbl>
#> 1  1999    80        5950        5471     191862  191364 11421  191613 0.0596
#> # ℹ 2 more variables: q <dbl>, p <dbl>
```
