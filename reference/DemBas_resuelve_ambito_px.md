# Resuelve un ámbito (nombre, código o etiqueta) en datos PC-Axis

Busca un ámbito en las categorías territoriales de un data.frame PC-Axis
(leído con \[DemBas_read_px()\]) aceptando el nombre sin código
(\`"Andalucia"\`), el código de dos dígitos (\`"01"\`) o la etiqueta
completa (\`"01 Andalucía"\`), sin distinguir mayúsculas ni acentos. Es
el paso previo para filtrar las tablas 59238/56945 y preparar datos de
pirámide con \[DemBas_datos_piramide_px()\].

## Usage

``` r
DemBas_resuelve_ambito_px(
  datos,
  ambito,
  tipo = c("auto", "espana", "ccaa", "provincia")
)
```

## Arguments

- datos:

  data.frame PC-Axis (ver \[DemBas_ambitos_px()\]).

- ambito:

  Nombre, código o etiqueta del ámbito buscado (\`"España"\`,
  \`"Andalucía"\`, \`"01"\`, \`"Sevilla"\`, …).

- tipo:

  \`"auto"\` (busca en España, CCAA y provincias), \`"espana"\`,
  \`"ccaa"\` o \`"provincia"\`. Por defecto \`"auto"\`.

## Value

Lista con \`ambito\` (nombre sin código), \`ambito_tipo\`, \`codigo\`
(dos dígitos; \`"00"\` para España), \`etiqueta\` (valor exacto en la
columna territorial, \`NA\` si la tabla no tiene dicha columna) y
\`columna\` (nombre de la columna territorial).

## Examples

``` r
px <- data.frame(
  Comunidades.y.ciudades.autónomas = c("01 Andalucía", "02 Aragón",
                                       "Total Nacional"),
  value = c(8631862, 1350000, 48619695))
DemBas_resuelve_ambito_px(px, "Andalucia")
#> $ambito
#> [1] "Andalucía"
#> 
#> $ambito_tipo
#> [1] "ccaa"
#> 
#> $codigo
#> [1] "01"
#> 
#> $etiqueta
#> [1] "01 Andalucía"
#> 
#> $columna
#> [1] "Comunidades.y.ciudades.autónomas"
#> 
DemBas_resuelve_ambito_px(px, "01")
#> $ambito
#> [1] "Andalucía"
#> 
#> $ambito_tipo
#> [1] "ccaa"
#> 
#> $codigo
#> [1] "01"
#> 
#> $etiqueta
#> [1] "01 Andalucía"
#> 
#> $columna
#> [1] "Comunidades.y.ciudades.autónomas"
#> 
DemBas_resuelve_ambito_px(px, "España")
#> $ambito
#> [1] "España"
#> 
#> $ambito_tipo
#> [1] "espana"
#> 
#> $codigo
#> [1] "00"
#> 
#> $etiqueta
#> [1] "Total Nacional"
#> 
#> $columna
#> [1] "Comunidades.y.ciudades.autónomas"
#> 
```
