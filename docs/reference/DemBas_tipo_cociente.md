# Clasificacion de cocientes demograficos: proporcion, razon, tasa y probabilidad

Aplica la tipologia clasica de los cocientes demograficos (E2.4 de los
apuntes) segun la naturaleza de numerador y denominador, si el numerador
esta incluido en el denominador y si el cociente tiene dimension
temporal:

|  |  |  |
|----|----|----|
| \`num_tipo\` | \`den_tipo\`, \`incluido\`, \`temporal\` | resultado |
| \`"flujo"\` | \`"semipoblacion"\` (o \`"poblacion_media"\`), \`temporal = TRUE\` | \`"Tasa"\` (flujo / poblacion media; p. ej. TBN) |
| \`"flujo"\` | \`"poblacion_expuesta"\`, \`"stock"\` o \`"flujo"\` con \`incluido = TRUE\`, \`temporal = TRUE\` | \`"Probabilidad"\` (supervivientes de una generacion / efectivo inicial expuesto) |
| \`"stock"\` | \`"stock"\` con \`incluido = TRUE\`, \`temporal = FALSE\` | \`"Proporcion"\` (p. ej. 15-30 anos / poblacion total, en %) |
| resto | — | \`"Razon"\` (numerador no incluido o sin dimension temporal; p. ej. 15-30 anos / 65 y mas anos) |

Los cuatro argumentos aceptan escalares o vectores reciclables y
devuelven un vector de caracteres de la misma longitud. Las etiquetas
con acento se escriben con acentos en la documentacion, mientras que en
el codigo R se generan mediante escapes Unicode para mantener \`R CMD
check\` limpio.

## Usage

``` r
DemBas_tipo_cociente(num_tipo, den_tipo, incluido = TRUE, temporal = TRUE)
```

## Arguments

- num_tipo:

  \`"flujo"\` o \`"stock"\`: naturaleza del numerador.

- den_tipo:

  \`"stock"\`, \`"semipoblacion"\` (alias \`"poblacion_media"\`),
  \`"poblacion_expuesta"\` o \`"flujo"\`: naturaleza del denominador.

- incluido:

  Logico: si el numerador esta incluido en el denominador (mismo
  conjunto o misma generacion expuesta al riesgo).

- temporal:

  Logico: si el cociente lleva dimension temporal (requerido para
  \`"Tasa"\` y \`"Probabilidad"\`).

## Value

Vector de caracteres con \`"Proporción"\`, \`"Razón"\`, \`"Tasa"\` o
\`"Probabilidad"\`.

## Examples

``` r
## E2.4: los cuatro tipos de cociente
DemBas_tipo_cociente("flujo", "semipoblacion", incluido = FALSE, temporal = TRUE)
#> [1] "Tasa"
DemBas_tipo_cociente("stock", "stock", incluido = TRUE, temporal = FALSE)
#> [1] "Proporción"
DemBas_tipo_cociente("stock", "stock", incluido = FALSE, temporal = FALSE)
#> [1] "Razón"
DemBas_tipo_cociente("flujo", "poblacion_expuesta", incluido = TRUE, temporal = TRUE)
#> [1] "Probabilidad"
```
