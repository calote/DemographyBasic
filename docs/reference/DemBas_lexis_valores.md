# Diagrama de Lexis con valores en los triángulos

Dibuja uno o varios paneles de Lexis (periodo en el eje x, edad en el
eje y, cohortes como diagonales a 45°) colocando los valores de cada
cuadrado en sus dos triángulos: el superior izquierdo (\`sup_izq\`) y el
inferior derecho (\`inf_der\`), separados por la diagonal de su cohorte.
Es el formato habitual de los ejercicios de Lexis: defunciones por edad
y año, flujos y efectivos, etc. Ejemplos de este tipo de diagramas
aparecen en los manuales clásicos de ejercicios de demografía (p. ej.
Susino, 2016).

## Usage

``` r
DemBas_lexis_valores(
  datos,
  anio = NULL,
  aniosEje = NULL,
  edades = NULL,
  cohortes = NULL,
  superficie = NULL,
  pasillo = c("ninguno", "transversal", "longitudinal"),
  cohorte_resaltada = NULL,
  fuente = NULL,
  pie = NULL,
  pos_sup = c(0.27, 0.82),
  pos_inf = c(0.72, 0.2)
)
```

## Arguments

- datos:

  Data.frame con:

  panel

  :   (Opcional) Nombre del panel (p. ej. "Varones", "Mujeres"). Si
      falta, un solo panel sin título interior.

  anio

  :   (Opcional si se da \`anio\`.) Año inicial de cada cuadrado.

  edad

  :   Edad inferior del cuadrado.

  sup_izq

  :   Valor del triángulo superior izquierdo (NA = sin rótulo).

  inf_der

  :   Valor del triángulo inferior derecho (NA = sin rótulo).

- anio:

  Año inicial de los cuadrados, si no viene en \`datos\`.

- aniosEje:

  Vector \`c(x0, x1)\`: rectángulo dibujado en el eje de periodo. Por
  defecto, dos años antes del primero de los datos hasta 1.62 años
  después del último.

- edades:

  Vector \`c(y0, y1)\` del eje de edades. Por defecto, \`c(min(edad)-1,
  max(edad)+3)\`.

- cohortes:

  Vector de años de nacimiento para rotular a la derecha (\`G1950\`,
  ...). \`NULL\` = sin rótulos de cohorte.

- superficie:

  Vector \`c(anio0, anio1, edad0, edad1)\`: rectángulo a sombrear.
  \`NULL\` = ninguno.

- pasillo:

  \`"ninguno"\`, \`"transversal"\` (franja vertical del año o años de
  \`datos\`) o \`"longitudinal"\` (banda diagonal de la cohorte
  \`cohorte_resaltada\`).

- cohorte_resaltada:

  Año de nacimiento de la cohorte a resaltar en rojo (y de la banda si
  \`pasillo = "longitudinal"\`).

- fuente:

  Texto de fuente al pie (sobre el pie de figura).

- pie:

  Texto del pie de figura.

- pos_sup:

  Posición del valor \`sup_izq\` dentro del cuadrado, como
  \`c(desplazamiento en x, desplazamiento en y)\` desde su esquina
  inferior izquierda. Por defecto \`c(0.27, 0.82)\`.

- pos_inf:

  Posición del valor \`inf_der\`. Por defecto \`c(0.72, 0.20)\`.

## Value

Un objeto ggplot/patchwork (para imprimir o guardar con \`ggsave()\`).

## Details

Detalles importantes:

- Cada fila de \`datos\` es un cuadrado: \`(anio, anio+1) x (edad,
  edad+1)\`. Puede haber varios años (rejilla de varios cuadrados por
  fila) y varios paneles (columna \`panel\`).

- Las diagonales de cohorte que dibuja LexisPlotR son líneas infinitas y
  se derraman fuera del panel; aquí se retiran y se redibujan como
  segmentos recortados al rectángulo útil, con la misma geometría.

- \`superficie\` sombrea un rectángulo (p. ej. el periodo-edad de una
  tasa, o el cuadrado de un suceso); \`pasillo = "transversal"\` sombrea
  la franja vertical de un año (análisis de periodo) y \`pasillo =
  "longitudinal"\` la banda diagonal de una cohorte (seguimiento de una
  generación). Son las dos lecturas clásicas del diagrama de Lexis.

- \`cohortes\` escribe los rótulos \`G\<anio\>\` a la derecha del panel,
  a la altura de cada diagonal.

## Examples

``` r
## Datos de ejemplo: defunciones en España en 2011, edades 55 a 60
datos22 <- rbind(
  data.frame(panel = "Varones", anio = 2011, edad = 60:55,
             sup_izq = c(1049, 940, 992, 892, 857, 777),
             inf_der = c(1087, 1078, 973, 918, 927, 798)),
  data.frame(panel = "Mujeres", anio = 2011, edad = 60:55,
             sup_izq = c(422, 454, 410, 385, 395, 315),
             inf_der = c(488, 474, 402, 416, 399, 351)))
DemBas_lexis_valores(datos22, aniosEje = c(2009, 2012.62),
                     edades = c(54, 63), cohortes = 1950:1956)
#> Warning: The `size` argument of `element_line()` is deprecated as of ggplot2 3.4.0.
#> ℹ Please use the `linewidth` argument instead.
#> ℹ The deprecated feature was likely used in the LexisPlotR package.
#>   Please report the issue to the authors.
#> Scale for x is already present.
#> Adding another scale for x, which will replace the existing scale.
#> Scale for y is already present.
#> Adding another scale for y, which will replace the existing scale.
#> Scale for x is already present.
#> Adding another scale for x, which will replace the existing scale.
#> Scale for y is already present.
#> Adding another scale for y, which will replace the existing scale.

```
