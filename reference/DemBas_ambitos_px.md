# Ámbitos territoriales presentes en un data.frame PC-Axis

Lista los ámbitos (España, comunidades autónomas o provincias) que
aparecen en la columna territorial de un data.frame leído con
\[DemBas_read_px()\] (tablas INE 59238, 56945, etc.), con su código INE
de dos dígitos, su nombre sin código y la etiqueta completa tal como
viene en el fichero.

## Usage

``` r
DemBas_ambitos_px(datos, tipo = c("ccaa", "provincia", "espana"))
```

## Arguments

- datos:

  data.frame devuelto por \[DemBas_read_px()\] o
  \[DemBas_import_px_INE()\].

- tipo:

  \`"ccaa"\`, \`"provincia"\` o \`"espana"\`. Por defecto \`"ccaa"\`.

## Value

data.frame con columnas \`ambito_tipo\`, \`codigo\`, \`ambito\`,
\`etiqueta\` y \`columna\` (nombre de la columna territorial en
\`datos\`). Para \`"espana"\` devuelve una fila con código \`"00"\` y,
si la tabla no tiene columna territorial, \`etiqueta\` y \`columna\` son
\`NA\`.

## Examples

``` r
px <- data.frame(
  Comunidades.y.ciudades.autónomas = c("01 Andalucía", "02 Aragón",
                                       "Total Nacional"),
  value = c(8631862, 1350000, 48619695))
DemBas_ambitos_px(px, "ccaa")
#>   ambito_tipo codigo    ambito     etiqueta                          columna
#> 1        ccaa     01 Andalucía 01 Andalucía Comunidades.y.ciudades.autónomas
#> 2        ccaa     02    Aragón    02 Aragón Comunidades.y.ciudades.autónomas
DemBas_ambitos_px(px, "espana")
#>   ambito_tipo codigo ambito       etiqueta                          columna
#> 1      espana     00 España Total Nacional Comunidades.y.ciudades.autónomas
```
