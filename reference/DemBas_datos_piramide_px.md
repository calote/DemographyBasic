# Prepara datos de pirámide quinquenal desde una tabla PC-Axis del INE

Filtra una tabla ECP del INE (59238 por CCAA o 56945 por provincias,
leída con \[DemBas_read_px()\]) para un ámbito y uno o varios años a 1
de enero, agrupa la población por sexo y grupos quinquenales de edad con
\[DemBas_anade_GEdad5()\] y devuelve el formato que exigen
\[DemBas_piramide_ggplot2()\] y
\[DemBas_piramides_enfrentadas_ggplot2()\]: columnas \`Edad\` (factor
ordenado), \`Sexo\` (\`"Hombre"\`/\`"Mujer"\`), \`Poblacion\` y \`Caso\`
(año como carácter). El ámbito se resuelve con
\[DemBas_resuelve_ambito_px()\], aceptando nombre, código o etiqueta; la
tabla puede no tener columna territorial si el ámbito es España.

## Usage

``` r
DemBas_datos_piramide_px(datos, ambito, anos)
```

## Arguments

- datos:

  data.frame PC-Axis con columnas \`Periodo\`, \`Sexo\`, \`Edad.simple\`
  y \`value\` (y, salvo para España sin columna territorial, la columna
  de CCAA o provincias).

- ambito:

  Nombre, código o etiqueta del ámbito (ver
  \[DemBas_resuelve_ambito_px()\]).

- anos:

  Uno o varios años (a 1 de enero) a incluir.

## Value

tibble con columnas \`Edad\`, \`Sexo\`, \`Poblacion\` y \`Caso\`, una
fila por grupo quinquenal, sexo y año.

## See also

\[DemBas_piramide_ggplot2()\],
\[DemBas_piramides_enfrentadas_ggplot2()\],
\[DemBas_datos_piramide_ine()\] para descargar la tabla en un paso.

## Examples

``` r
datos9663 <- DemBas_read_px(system.file("examples/9663.px",
                                        package = "DemographyBasic"))
piramide_2018 <- DemBas_datos_piramide_px(datos9663, "España", 2018)
head(piramide_2018)
#> # A tibble: 6 × 4
#>   Edad  Sexo   Poblacion Caso 
#>   <fct> <chr>      <dbl> <chr>
#> 1 0-4   Hombre  1084400. 2018 
#> 2 0-4   Mujer   1021827. 2018 
#> 3 5-9   Hombre  1250866. 2018 
#> 4 5-9   Mujer   1173108. 2018 
#> 5 10-14 Hombre  1261153. 2018 
#> 6 10-14 Mujer   1187212. 2018 
```
