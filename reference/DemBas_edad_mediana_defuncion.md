# Edad mediana a la defunción de una tabla de vida

Edad a la que ha muerto la mitad de la cohorte, obtenida por
interpolación lineal entre las dos edades exactas cuyos supervivientes
rodean la mitad de la raíz (\`lx\[1\] / 2\`).

## Usage

``` r
DemBas_edad_mediana_defuncion(x, lx)
```

## Arguments

- x:

  Vector de edades exactas, creciente.

- lx:

  Supervivientes a cada edad exacta; el primero es la raíz.

## Value

Un número: la edad mediana a la defunción.

## Examples

``` r
DemBas_edad_mediana_defuncion(c(0, 85, 90), c(100000, 50707.48, 29340.94))
#> [1] 85.16556
```
