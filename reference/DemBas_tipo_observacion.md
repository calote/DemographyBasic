# Clasificacion geometrica de una observacion del diagrama de Lexis

Clasifica cada observacion segun dos criterios:

- \`tipo\`: \`"stock"\` (efectivo en un instante: punto o segmento
  vertical sobre la linea de contemporaneos, cuando se da \`fecha\`) o
  \`"flujo"\` (sucesos a lo largo de un intervalo: segmento horizontal,
  rectangulo, triangulo o paralelogramo).

- \`orientacion\`: \`"transversal"\` (lectura periodo-edad, analisis de
  periodo), \`"longitudinal"\` (lectura cohorte-edad, seguimiento de una
  generacion) o \`"cohorte-periodo"\` (una generacion a lo largo de un
  periodo).

- \`geometria\`: descripcion de la forma correspondiente.

Reglas de decision (una dimension se considera presente si su argumento
no es \`NULL\`, \`NA\` ni \`FALSE\`; valores logicalos
\`TRUE\`/\`FALSE\` tambien son admitidos como indicadores de
presencia/ausencia):

|  |  |  |
|----|----|----|
| \`fecha\` presente (o ninguna dimension) | stock | transversal; punto o segmento vertical segun haya \`edad\` |
| \`periodo\` + \`edad\`, sin \`cohorte\` | flujo | transversal; rectangulo (celda periodo x edad) |
| \`cohorte\` + \`edad\`, sin \`periodo\` | flujo | longitudinal; paralelogramo (banda de cohorte x edad) |
| \`cohorte\` + \`periodo\`, sin \`edad\` | flujo | cohorte-periodo; paralelogramo (banda de cohorte x periodo) |
| las tres dimensiones | flujo | longitudinal; triangulo dentro de la celda (requiere estadistica con generacion) |
| solo \`edad\` (o \`edad_punto = TRUE\`) | flujo | transversal; segmento horizontal sobre la linea de aniversario (flujo a edad exacta) |
| solo \`cohorte\` | flujo | longitudinal; segmento diagonal |
| solo \`periodo\` | flujo | transversal; segmento horizontal de periodo |

Acepta escalares o vectores en los cuatro argumentos (los escalares se
reciclan; longitudes distintas mayores que 1 producen un error). Con
\`formato = "data.frame"\` devuelve una tabla con \`tipo\`,
\`orientacion\`, \`geometria\` y \`dimensiones\`; con \`formato =
"etiqueta"\`, un vector de etiquetas \`"\<tipo\> / \<orientacion\>"\`.

Se aplica a los ejercicios E2.1, E2.2 y E2.3 de los apuntes (stocks a
1-1-2004 y 1-1-2005 frente a flujos por celda, triangulo, paralelogramo
y edad exacta).

## Usage

``` r
DemBas_tipo_observacion(
  periodo,
  edad,
  cohorte = NULL,
  fecha = NULL,
  edad_punto = FALSE,
  formato = c("data.frame", "etiqueta")
)
```

## Arguments

- periodo:

  Valor, vector o logico que identifica la dimension periodo (p. ej.
  \`2002\`); \`NULL\`/\`NA\`/\`FALSE\` si la observacion no la
  especifica.

- edad:

  Valor, vector o logico que identifica la dimension edad (p. ej.
  \`75\`); \`NULL\`/\`NA\`/\`FALSE\` si no aparece.

- cohorte:

  Valor, vector o logico que identifica la generacion (ano de
  nacimiento); \`NULL\`/\`NA\`/\`FALSE\` si no aparece.

- fecha:

  Fecha (o vector de fechas) de referencia de un stock, o
  \`TRUE\`/\`FALSE\` como indicador. Si no es \`NULL\` y no es
  \`NA\`/\`FALSE\`, la observacion se clasifica como \`"stock"\`.

- edad_punto:

  Logico escalar o vector: si \`TRUE\` para una observacion de tipo
  \`"flujo"\`, la edad se refiere a una edad \*\*exacta\*\* (linea
  horizontal de aniversario, como los 27.750 llegados a los 27 anos en
  E2.3) y no a un intervalo de edad cumplida.

- formato:

  \`"data.frame"\` (por defecto) o \`"etiqueta"\`.

## Value

Data.frame con \`tipo\`, \`orientacion\`, \`geometria\` y
\`dimensiones\` (una fila por observacion), o vector de etiquetas si
\`formato = "etiqueta"\`.

## Examples

``` r
## E2.1: flujo periodo-edad, triangulo de cohorte y stock en fecha
DemBas_tipo_observacion(periodo = 2001, edad = 75)
#>    tipo orientacion                                     geometria   dimensiones
#> 1 flujo transversal rectangulo (cuadrado periodo x edad cumplida) periodo, edad
DemBas_tipo_observacion(periodo = 2002, edad = 75, cohorte = 1927)
#>    tipo  orientacion
#> 1 flujo longitudinal
#>                                                                  geometria
#> 1 triangulo dentro de la celda (tres dimensiones: periodo, edad y cohorte)
#>              dimensiones
#> 1 periodo, edad, cohorte
DemBas_tipo_observacion(periodo = NULL, edad = 0,
                        fecha = as.Date("2004-01-01"))
#>    tipo orientacion
#> 1 stock transversal
#>                                                                          geometria
#> 1 segmento vertical sobre la linea de contemporaneos (stock por edad en una fecha)
#>   dimensiones
#> 1 edad, fecha
DemBas_tipo_observacion(c(2001, 2001, NA), c(75, 75, 75),
                        c(NA, 1926, NA), formato = "etiqueta")
#> [1] "flujo / transversal"  "flujo / longitudinal" "flujo / transversal" 
```
