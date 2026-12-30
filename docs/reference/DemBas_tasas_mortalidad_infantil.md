# Tasas de mortalidad neonatal, posneonatal, infantil y bruta

Calcula los componentes de la mortalidad infantil con sus denominadores
correctos (nacidos vivos del mismo periodo) y, opcionalmente, la tasa
bruta de mortalidad sobre la poblacion media. Admite escalares o series
de varios periodos.

## Usage

``` r
DemBas_tasas_mortalidad_infantil(
  Nacimientos,
  Def_menos_1_mes,
  Def_menos_1_anio,
  Def_totales = NULL,
  PobMedia = NULL,
  por_mil = TRUE
)
```

## Arguments

- Nacimientos:

  Numero (o vector) de nacidos vivos del periodo. Debe ser finito y
  positivo.

- Def_menos_1_mes:

  Defunciones ocurridas antes de cumplir un mes.

- Def_menos_1_anio:

  Defunciones ocurridas antes de cumplir un ano; debe ser mayor o igual
  que \`Def_menos_1_mes\`.

- Def_totales:

  Total de defunciones del periodo (opcional; requiere \`PobMedia\`).

- PobMedia:

  Poblacion media del periodo (opcional; requiere \`Def_totales\` y debe
  ser positiva).

- por_mil:

  Logico. Si \`TRUE\` (por defecto), las tasas se expresan por cada 1000
  (por mil); si \`FALSE\`, en tanto por uno.

## Value

Tibble de una fila por periodo con columnas \`Neonatal\`,
\`Posneonatal\`, \`Infantil\` y, cuando se aportan los totales,
\`Total\`.

## Details

Las tres primeras tasas utilizan \`Nacimientos\` como denominador:

- Neonatal:

  \\1000 \cdot D\_{\<1\\mes} / Nacimientos\\

- Posneonatal:

  \\1000 \cdot (D\_{\<1\\anio} - D\_{\<1\\mes}) / Nacimientos\\

- Infantil:

  \\1000 \cdot D\_{\<1\\anio} / Nacimientos\\

La tasa \`Total\` (bruta de mortalidad) solo se calcula si se facilitan
a la vez \`Def_totales\` y \`PobMedia\`: \\1000 \cdot Def\_{totales} /
PobMedia\\. Con \`por_mil = FALSE\` se devuelven las mismas tasas en
tanto por uno.

## Examples

``` r
DemBas_tasas_mortalidad_infantil(410583, 772, 1120, 410611, 46564570)
#> # A tibble: 1 × 4
#>   Neonatal Posneonatal Infantil Total
#>      <dbl>       <dbl>    <dbl> <dbl>
#> 1     1.88       0.848     2.73  8.82
DemBas_tasas_mortalidad_infantil(410583, 772, 1120, por_mil = FALSE)
#> # A tibble: 1 × 3
#>   Neonatal Posneonatal Infantil
#>      <dbl>       <dbl>    <dbl>
#> 1  0.00188    0.000848  0.00273
```
