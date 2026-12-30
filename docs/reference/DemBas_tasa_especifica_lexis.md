# Tasa especifica de fecundidad (o mortalidad) a partir de los dos triangulos del Lexis

Calcula tasas especificas por 1.000 a partir de los dos triangulos de la
celda o banda del diagrama de Lexis. La diferencia esencial entre los
dos tipos de observacion esta en el \*\*denominador\*\*:

- \`"periodo_edad"\` (observacion transversal, celda periodo x edad
  cumplida): el numerador suma los dos triangulos de la misma celda
  \`(t, x)\` —\`vNac_x_c1 + vNac_x_c2\`— y el denominador promedia los
  stocks de la \*\*misma edad x\*\* a 1-1-t y a 1-1-(t+1), \`P_x_t1\` y
  \`P_x2_t2\` (poblacion a la misma edad x en ambas fechas). Formula:
  \$\$(vNac\_{x}^{c1} + vNac\_{x}^{c2}) / \left\[\frac{P_x(t_1) +
  P_x(t_2)}{2}\right\] \cdot 1000\$\$

- \`"cohorte_periodo"\` (observacion de una generacion a lo largo del
  ano t): el numerador suma todos los sucesos de esa cohorte en el ano,
  \`sum(vNac_c_t) = sum(vNac_x_c1) + sum(vNac_x_c2)\`, y el denominador
  promedia los stocks de la \*\*misma cohorte con edades desplazadas\*\*
  en las dos fechas: \`P_x_t1\` (edad x a 1-1-t) y \`P_x2_t2\` (edad x+1
  a 1-1-(t+1)). Formula: \$\$\frac{\sum vNac_c^t} {\left\[\frac{\sum
  P_x(t_1) + \sum P\_{x+1}(t_2)}{2}\right\]} \cdot 1000\$\$

En \`periodo_edad\` los cuatro argumentos pueden ser vectores de la
misma longitud (una tasa por celda/grupo), reciclando escalares; en
\`cohorte_periodo\` los numeradores se suman y \`P_x_t1\` y \`P_x2_t2\`
deben tener longitudes iguales o ser ambos escalares. \`amplitud\`
permite escalar el resultado cuando se agrupan \`amplitud\` edades o
anos elementales en un unico cociente (suma de tasas especificas, base
del indice sintetico); con \`amplitud = 1\` (por defecto) se aplican
literalmente las formulas anteriores.

Ejemplos de los apuntes (E4.2): \`periodo_edad\` de 26 anos en 2002 =
\`(9056 + 8723) / mean(c(355700, 366760)) \* 1000 = 49,21795\` ‰;
cohorte-periodo de la G1970 en 2002 = \`(16974 + 17587) / mean(c(343393,
352267)) \* 1000 = 99,36176\` ‰.

## Usage

``` r
DemBas_tasa_especifica_lexis(
  vNac_x_c1,
  vNac_x_c2,
  P_x_t1,
  P_x2_t2,
  tipo = c("periodo_edad", "cohorte_periodo"),
  amplitud = 1
)
```

## Arguments

- vNac_x_c1:

  Vector numerico: sucesos del primer triangulo de la celda (generacion
  que aun no ha cumplido la edad x al inicio del ano, \`cohorte = anio -
  edad - 1\`).

- vNac_x_c2:

  Vector numerico: sucesos del segundo triangulo de la celda (generacion
  que ya cumplio la edad x al inicio del ano, \`cohorte = anio -
  edad\`).

- P_x_t1:

  Vector numerico: poblacion (stock) a la fecha inicial \`t1\`. En
  \`periodo_edad\`, a edad x; en \`cohorte_periodo\`, a la edad de la
  cohorte en \`t1\`.

- P_x2_t2:

  Vector numerico: poblacion (stock) a la fecha final \`t2\`. En
  \`periodo_edad\`, a la \*\*misma edad x\*\*; en \`cohorte_periodo\`, a
  la edad desplazada de la cohorte en \`t2\`.

- tipo:

  \`"periodo_edad"\` (por defecto) o \`"cohorte_periodo"\`; se admite
  coincidencia parcial.

- amplitud:

  Numerico escalar positivo: factor de escala para tasas agregadas sobre
  varias edades o periodos unitarios (1 = tasa especifica simple por
  1.000).

## Value

Vector numerico con la tasa (o tasas) en tantos por mil.

## Examples

``` r
## E4.2 d) TEF periodo-edad de 26 anos en 2002
DemBas_tasa_especifica_lexis(9056, 8723, 355700, 366760,
                             tipo = "periodo_edad")
#> [1] 49.21795
## E4.2 e) TEF cohorte-periodo de la generacion 1970 en 2002
DemBas_tasa_especifica_lexis(16974, 17587, 343393, 352267,
                             tipo = "cohorte_periodo")
#> [1] 99.36176
```
