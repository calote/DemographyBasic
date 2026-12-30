# Completar una celda perdida de una tabla de vida abreviada

Rellena una unica celda \`NA\` de una tabla de vida abreviada a partir
de las relaciones entre columnas y de las filas vecinas. Devuelve la
tabla con la celda completada, sin modificar ninguna otra casilla.

## Usage

``` r
DemBas_completar_celda_tba(tabla, edad, columna, nMx = NULL, amplitud = NULL)
```

## Arguments

- tabla:

  \`data.frame\` o tibble con la tabla de vida abreviada.

- edad:

  Etiqueta de la fila cuya celda se va a completar (valor unico de la
  columna de edades).

- columna:

  Nombre de la columna a completar (\`lx\`, \`ndx\`, \`nqx\`, \`npx\`,
  \`nLx\`, \`Tx\`, \`ex\`, o sus alias \`dx\`, \`qx\`, \`px\`, \`Lx\`).

- nMx:

  Vector opcional con las tasas centralizadas de mortalidad del
  intervalo (en tanto por uno, no por mil), de la longitud de \`tabla\`;
  se usa como ultimo recurso para \`nqx\` y \`nLx\` en la ultima fila.

- amplitud:

  Numero o vector opcional con la amplitud \`n\` de cada fila; por
  defecto se toma de la columna \`n\` o de las diferencias de edades.

## Value

La tabla original con la celda indicada completada.

## Details

Las relaciones utilizadas (con \`n\` la amplitud del intervalo) son:

- \\l\_{x+n} = l_x - {}\_n d_x\\ (o \\l_x - n\\d_x\\ si la tabla trae
  una columna \`dx\` de defunciones anuales);

- \\{}\_n L_x = (n/2)(l_x + l\_{x+n})\\;

- \\T_x = T\_{x+n} + {}\_n L_x\\;

- \\e_x = T_x / l_x\\;

- \\{}\_n q_x = {}\_n d_x / l_x\\ (o \\1 - {}\_n p_x\\);

- \\{}\_n p_x = 1 - {}\_n q_x\\.

En la tabla de vida abreviada estandar del paquete, \`ndx\` son las
defunciones totales del intervalo (\\{}\_n d_x = l_x {}\_n q_x\\), de
modo que \\l(x+n) = lx - ndx\\. Se admiten alias
(\`qx\`/\`px\`/\`Lx\`/\`dx\`) y se produce un error explicito si no hay
datos vecinos suficientes para despejar la celda.

## Examples

``` r
tb <- data.frame(
  Edad = c("0", "1", "5", "10"),
  n = c(1, 4, 5, 5),
  nqx = c(0.00391, 0.00108, NA, 0.00080),
  npx = c(0.99609, NA, 0.99935, 0.99920),
  lx = c(100000, 99609, 99501, NA),
  ndx = c(391, 108, 65, 80),
  nLx = c(99726, 398220, 497345, NA),
  Tx = c(7959166, 7859439, 7461219, 6963875),
  ex = c(79.59, 78.90, 74.99, NA),
  stringsAsFactors = FALSE
)
DemBas_completar_celda_tba(tb, "5", "nqx")$nqx[3]
#> [1] 0.00065
DemBas_completar_celda_tba(tb, "10", "lx")$lx[4]
#> [1] 99436
```
