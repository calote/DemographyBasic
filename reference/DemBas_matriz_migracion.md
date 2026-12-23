# Matriz de migraciones: saldos y mapa de calor

A partir de una matriz cuadrada origen x destino (la diagonal son los
movimientos internos a cada territorio), calcula por territorio los
emigrantes (suma de la fila sin la diagonal), los inmigrantes (suma de
la columna sin la diagonal), el saldo neto, el volumen de intercambio y
el índice de efectividad migratoria (100 x \|saldo\| / (emigrantes +
inmigrantes)), y dibuja la matriz como mapa de calor con los totales
marginales.

## Usage

``` r
DemBas_matriz_migracion(
  matriz,
  titulo = NULL,
  fuente = NULL,
  pie = NULL,
  escala = c("lineal", "log")
)
```

## Arguments

- matriz:

  Matriz cuadrada numérica con \`rownames\` = orígenes y \`colnames\` =
  destinos (en el mismo orden). La diagonal contiene los movimientos
  internos y se excluye de emigrantes/inmigrantes.

- titulo:

  Título del gráfico (\`NULL\` = ninguno).

- fuente:

  Texto de fuente al pie.

- pie:

  Texto del pie de figura.

- escala:

  \`"lineal"\` o \`"log"\` para el color del mapa de calor (útil cuando
  un flujo domina la matriz).

## Value

Lista con \`saldos\` (data.frame por territorio), \`totales\` (flujos
totales) y \`grafico\` (objeto ggplot2 del mapa de calor).

## Examples

``` r
m <- matrix(c(900,  20,  30,
               15, 800,  40,
               25,  35, 700), nrow = 3, byrow = TRUE,
            dimnames = list(c("A", "B", "C"), c("A", "B", "C")))
r <- DemBas_matriz_migracion(m)
r$saldos
#>   territorio emigrantes inmigrantes saldo_neto intercambio efectividad
#> 1          A         50          40        -10          90   11.111111
#> 2          B         55          55          0         110    0.000000
#> 3          C         60          70         10         130    7.692308
```
