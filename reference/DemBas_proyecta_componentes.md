# Proyección de población por el método de cohortes-componentes

Hace avanzar una población por edad y sexo aplicando en cada paso, en
este orden:

1.  Nacimientos: N = suma_x f_x \* P_x^F (fecundidad por edad de la
    madre), repartidos entre sexos según \`prop_mujeres\`.

2.  Supervivencia: cada grupo pasa al siguiente con la razón de
    supervivencia de la tabla de mortalidad, p_x(paso) = l(x+paso)/l(x).
    El último grupo es abierto: sus supervivientes permanecen en él.

3.  Migración neta: se suma (resta) el saldo migratorio de cada edad y
    sexo en el grupo de destino.

El paso puede ser de 1 año (edades simples) o quinquenal (grupos de
cinco años, \`paso = 5\`), como en los cuadros de Susino: en ese caso
las tasas de fecundidad son nacimientos por mujer \*durante el
quinquenio\* y \`supervivencia\` son los \$l_x\$ de los inicios de
grupo.

## Usage

``` r
DemBas_proyecta_componentes(
  poblacion,
  fecundidad,
  supervivencia,
  migracion_neta = NULL,
  n_anios = 5,
  paso = 1,
  prop_mujeres = 0.4878,
  anio_inicial = NULL
)
```

## Arguments

- poblacion:

  Data.frame \`edad, sexo, poblacion\`: población inicial. \`sexo\`
  admite "Mujer"/"Hombre" (también "F"/"M"); en la salida se normaliza a
  "Mujer"/"Hombre".

- fecundidad:

  Data.frame \`edad, tasa\`: nacimientos por mujer durante un paso, por
  edad de la madre. Las edades ausentes se tratan como cero.

- supervivencia:

  Data.frame \`edad, sexo, lx\`: supervivientes de la tabla de
  mortalidad por edad y sexo (debe cubrir \`edad + paso\` para todos los
  grupos salvo el último).

- migracion_neta:

  Data.frame \`edad, sexo, valor\` (opcional): saldo migratorio neto por
  paso y grupo de destino. \`NULL\` = cero.

- n_anios:

  Número de años a proyectar (en años de calendario; se divide en pasos
  de \`paso\` años).

- paso:

  Tamaño del paso en años: 1 (edades simples) o 5 (grupos quinquenales).

- prop_mujeres:

  Proporción de mujeres entre los nacimientos (por defecto 0.4878, unos
  105 varones por cada 100 mujeres).

- anio_inicial:

  Año de la población inicial. Si se da, la salida incluye el año
  inicial y los años son de calendario; si no, los años son pasos
  acumulados (5, 10, ... si \`paso = 5\`).

## Value

Lista con \`proyeccion\` (data.frame \`anio, edad, sexo, poblacion\`),
\`nacimientos\` (data.frame \`anio, nacimientos\`) y \`totales\`
(data.frame \`anio, poblacion_total\`).

## Details

Limitaciones: hipótesis constantes en todos los pasos; la migración neta
es la misma en cada paso; no hay estructura por estado civil ni
migraciones internacionales por origen/destino separadas.

## Examples

``` r
pob <- data.frame(
  edad = rep(0:2, 2),
  sexo = rep(c("Mujer", "Hombre"), each = 3),
  poblacion = c(100, 90, 80, 105, 95, 85))
fec <- data.frame(edad = 0:2, tasa = c(0, 0.5, 0.2))
sup <- data.frame(
  edad = rep(0:3, 2),
  sexo = rep(c("Mujer", "Hombre"), each = 4),
  lx = c(1000, 990, 980, 970, 1000, 985, 970, 955))
r <- DemBas_proyecta_componentes(pob, fec, sup, n_anios = 2,
                                 anio_inicial = 2000)
r$nacimientos
#>   anio nacimientos
#> 1 2001    61.00000
#> 2 2002    83.31818
r$totales
#>   anio poblacion_total
#> 1 2000        555.0000
#> 2 2001        611.0692
#> 3 2002        691.0462
```
