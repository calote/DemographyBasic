# Edad mediana de la poblacion agrupada por intervalos

Calcula la edad mediana por interpolacion lineal dentro del grupo que
contiene la mitad de la poblacion acumulada, a partir de los limites
inferiores de cada grupo y su amplitud comun.

## Usage

``` r
DemBas_edad_mediana_grupos(limites_inf, poblacion, amplitud = 5)
```

## Arguments

- limites_inf:

  Vector numerico con los limites inferiores de los grupos, en orden
  creciente.

- poblacion:

  Vector numerico no negativo con la poblacion de cada grupo, de la
  misma longitud que \`limites_inf\`; la suma debe ser positiva.

- amplitud:

  Numero positivo con la amplitud de cada grupo (5 para grupos
  quinquenales).

## Value

Un numero: la edad mediana estimada.

## Details

Se determina \\i = \min\\k: \sum\_{j \le k} P_j \ge P/2\\\\ y se
interpolan \\x_i + \frac{P/2 - \sum\_{j \< i} P_j}{P_i}\\n\\. Si la
mitad cae en el primer grupo, la poblacion previa se toma como 0.

## Examples

``` r
DemBas_edad_mediana_grupos(c(0, 5, 10), c(100, 300, 100), amplitud = 5)
#> [1] 7.5
DemBas_edad_mediana_grupos(c(0, 5), c(30, 70), amplitud = 5)
#> [1] 6.428571
```
