# Tasa neta de reproducción

Número medio de hijas por mujer que sobreviven hasta la edad de la madre
(longitud de la generación), incorporando la mortalidad femenina entre
el nacimiento y las edades reproductivas. Admite dos vías:

- Con probabilidades de supervivencia (tanto por uno)::

  \`amplitud_intEdad \* sum((vTEFf_x_t / 1000) \* vProbSupervivencia_x,
  na.rm = TRUE)\`, donde \`vProbSupervivencia_x = 5Lx / (5 \* l0)\`.

- Con la población estacionaria de la tabla de mortalidad::

  \`sum(vTEFf_x_t \* v5Lx, na.rm = TRUE) / (1000 \* l0)\`, donde
  \`v5Lx\` son las personas-año vividas en cada grupo de edad sobre una
  base de \`l0\` nacimientos anuales (habitualmente 100000).

## Usage

``` r
DemBas_dem_TasaNetaReproduccion_t(
  vTEFf_x_t,
  vProbSupervivencia_x = NULL,
  v5Lx = NULL,
  l0 = 1e+05,
  amplitud_intEdad = 1
)
```

## Arguments

- vTEFf_x_t:

  Vector numérico con las tasas específicas de fecundidad
  correspondientes a nacimientos femeninos, expresadas por cada 1000
  mujeres de cada grupo de edad.

- vProbSupervivencia_x:

  Vector numérico opcional con la probabilidad de que una hija sobreviva
  hasta la edad de la madre en cada grupo de edad (tanto por uno, entre
  0 y 1). Debe tener la misma longitud que \`vTEFf_x_t\`. No puede
  suministrarse junto con \`v5Lx\`.

- v5Lx:

  Vector numérico opcional con la población estacionaria (\`nLx\`) por
  grupo de edad de la tabla de mortalidad femenina, sobre una base de
  \`l0\` nacimientos. Debe tener la misma longitud que \`vTEFf_x_t\`. No
  puede suministrarse junto con \`vProbSupervivencia_x\`.

- l0:

  Valor numérico positivo con la base de nacimientos de la tabla de
  mortalidad de la que procede \`v5Lx\`. Por defecto 100000.

- amplitud_intEdad:

  Valor numérico positivo con la amplitud (en años) de los grupos de
  edad: 1 para edades simples, 5 para grupos quinquenales. Por defecto
  1.

## Value

Valor numérico único con la tasa neta de reproducción, en hijas por
mujer (valores inferiores a 1 indican fecundidad por debajo del
reemplazamiento).

## Examples

``` r
# Australia, 1996 (probabilidades de supervivencia, tanto por uno)
n_ninas <- c(5988, 21807, 40278, 37227, 15359, 2470, 61)
mujeres <- c(621542, 694273, 709746, 720453, 727555, 672182, 640985)
sup <- c(0.99175, 0.98985, 0.98792, 0.98566, 0.98261, 0.97826, 0.97152)
tef_f <- 1000 * n_ninas / mujeres
DemBas_dem_TasaNetaReproduccion_t(tef_f, vProbSupervivencia_x = sup,
                                  amplitud_intEdad = 5)
#> [1] 0.8603558

# España, 1999 (poblacion estacionaria 5Lx sobre l0 = 100000)
v5Lx <- c(496356, 495681, 494931, 493899, 492431, 490273, 487092)
DemBas_dem_TasaNetaReproduccion_t(tef_f, v5Lx = v5Lx, l0 = 100000)
#> [1] 0.862024
```
