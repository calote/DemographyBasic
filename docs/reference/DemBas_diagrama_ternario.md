# Diagrama ternario de estructuras por grandes grupos de edad

Representa composiciones de tres partes que suman 100 (jóvenes, adultos
y mayores) en un triángulo equilátero: cada vértice es el 100 comparar
territorios (un punto por territorio) y su evolución (trayectoria
uniendo los puntos por año), como en las figuras 10.9 y 10.10 de Susino
(2016).

## Usage

``` r
DemBas_diagrama_ternario(
  datos,
  trayectoria = FALSE,
  etiquetas = TRUE,
  fuente = NULL,
  pie = NULL
)
```

## Arguments

- datos:

  Data.frame con columnas:

  grupo

  :   Territorio o serie (p. ej. "España", "Andalucía").

  anio

  :   (Opcional) Año de cada punto; necesario para las trayectorias.

  p_joven, p_adulta, p_mayor

  :   Proporciones de cada grupo. Pueden venir en tanto por uno
      (suman 1) o en tanto por ciento (suman 100): se normalizan
      automáticamente.

- trayectoria:

  Lógico: unir los puntos de cada grupo en orden de \`anio\`.

- etiquetas:

  Lógico: rotular cada punto con su \`grupo\` (y el año, si hay columna
  \`anio\` y no hay trayectorias con varios años).

- fuente:

  Texto de fuente al pie.

- pie:

  Texto del pie de figura.

## Value

Un objeto ggplot2.

## Details

Detalles de lectura:

- Arriba: 100 adultos (15-64). Abajo a la izquierda: 100

- Las líneas de rejilla son paralelas a los lados, cada 20

- Con \`trayectoria = TRUE\` los puntos de cada \`grupo\` se unen en
  orden de \`anio\`, mostrando la evolución de la estructura.

## Examples

``` r
datos <- data.frame(
  grupo = c("España", "Andalucía", "Sierra Mágina"),
  p_joven = c(0.15, 0.19, 0.16),
  p_adulta = c(0.66, 0.63, 0.63),
  p_mayor = c(0.19, 0.18, 0.21))
DemBas_diagrama_ternario(datos)

```
