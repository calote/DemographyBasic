# Balance de una cohorte a lo largo de pasos sucesivos

Aplica la ecuacion de balance de una generacion a lo largo de una
sucesion de pasos (celdas o intervalos del diagrama de Lexis), partiendo
de un stock inicial \`S_0\` en \`(anio0, edad0)\`:

\$\$S_k = S_0 - \sum\_{j=1}^{k} salidas_j + \sum\_{j=1}^{k}
entradas_j\$\$

Cada paso avanza una unidad de calendario y una unidad de edad sobre la
diagonal de la cohorte, de modo que la generacion se mantiene constante:
\`anio_nacimiento = anio0 - edad0 - 1\` (regla de 1 de enero:
Calendario - Duracion - 1). El paso 0 reproduce el stock inicial.

Es el procedimiento de los ejercicios E2.1 y E2.3 de los apuntes: la
generacion 1976, con 30.000 efectivos de 25 anos cumplidos a 1-1-2002 y
salidas por emigracion 600, 750, 900, 1.000, 1.200 y 800, queda con
24.750 de 28 anos cumplidos a 1-1-2005, y 27.750 al llegar a la edad
exacta de 27 anos (tras las tres primeras salidas).

## Usage

``` r
DemBas_balance_cohorte(
  stock0,
  anio0,
  edad0,
  salidas,
  entradas = NULL,
  allow_negative = FALSE
)
```

## Arguments

- stock0:

  Numerico escalar: efectivo inicial de la cohorte (stock).

- anio0:

  Numerico escalar: ano del stock inicial (calendario).

- edad0:

  Numerico escalar: edad cumplida de la cohorte en \`anio0\`.

- salidas:

  Vector numerico de flujos de salida, ordenados por paso (uno por celda
  o intervalo); todos deben ser finitos y no negativos.

- entradas:

  Vector numerico de flujos de entrada, de la misma longitud que
  \`salidas\` o un escalar que se recicla. \`NULL\` equivale a ceros
  (poblacion cerrada, sin inmigracion).

- allow_negative:

  Logico escalar: si \`FALSE\` (por defecto) la funcion detiene con un
  error cuando algun stock es negativo; si \`TRUE\` permite stocks
  negativos emitiendo una advertencia (util para diagnosticar flujos
  incoherentes).

## Value

Data.frame con una fila por paso (0 a \`length(salidas)\`) y columnas
\`paso\`, \`anio\`, \`edad\`, \`stock\` y \`anio_nacimiento\`.

## Examples

``` r
## E2.3: generacion 1976, sin mortalidad ni inmigracion
bal <- DemBas_balance_cohorte(
  stock0 = 30000, anio0 = 2002, edad0 = 25,
  salidas = c(600, 750, 900, 1000, 1200, 800))
bal$stock[c(1, 4, 7)]
#> [1] 30000 27750 24750
bal$anio_nacimiento[1]
#> [1] 1976
```
