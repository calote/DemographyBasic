# Proyecta poblacion con modelos de crecimiento simple

Proyecta poblacion con modelos de crecimiento simple

## Usage

``` r
DemBas_proyeccion_lineal(
  datos,
  anos_proyeccion = 5,
  tasa_crecimiento = 0.01,
  metodo = c("exponencial", "geometrico", "lineal", "logistico"),
  K = NULL,
  t0 = 0,
  anio_inicial = NULL
)
```

## Arguments

- datos:

  Data frame inicial con columna \`poblacion\` (y opcionalmente
  \`edad\`, \`sexo\` y \`ano\`), o vector numerico con el total de
  poblacion.

- anos_proyeccion:

  Numero de anos a proyectar; admite valores fraccionarios (p. ej.
  \`16,07\` anos entre dos censos) o un vector de tiempos.

- tasa_crecimiento:

  Tasa de crecimiento anual (defecto 0.01 = 1 por ciento).

- metodo:

  \`"geometrico"\` (\\P_0(1+r)^t\\), \`"exponencial"\` (continuo, \\P_0
  e^{rt}\\), \`"lineal"\` (aritmetico, \\P_0(1+rt)\\) o \`"logistico"\`
  (\\K/(1+(K/P_0-1)e^{-rt})\\). Nota: en versiones anteriores
  \`"exponencial"\` calculaba el modelo geometrico; ahora ese
  comportamiento esta en \`"geometrico"\`.

- K:

  Umbral maximo de poblacion (solo para \`metodo = "logistico"\`); debe
  ser mayor que la poblacion inicial.

- t0:

  Ano u origen de la curva logistica (por defecto 0; el tiempo de la
  proyeccion se mide desde el origen de \`datos\`).

- anio_inicial:

  Opcional: ano calendario de \`datos\`, para etiquetar la columna
  \`ano\` de las proyecciones.

## Value

Lista con \`datos_base\`, \`proyecciones\` (data frame con la columna
\`ano\` y una fila por tiempo proyectado), \`metodo\`,
\`tasa_crecimiento\` y \`anos\`.

## Details

Proyeccion simple con tasa constante sin cambios en la estructura
etaria. Para proyecciones realistas, usar
\[DemBas_proyecta_componentes()\].

## Examples

``` r
DemBas_proyeccion_lineal(c(1000, 500), anos_proyeccion = 3,
                         tasa_crecimiento = 0.02, metodo = "geometrico")
#> $datos_base
#> [1] 1000  500
#> 
#> $proyecciones
#>   ano poblacion
#> 1   1  1020.000
#> 2   2   510.000
#> 3   3  1040.400
#> 4   1   520.200
#> 5   2  1061.208
#> 6   3   530.604
#> 
#> $metodo
#> [1] "geometrico"
#> 
#> $tasa_crecimiento
#> [1] 0.02
#> 
#> $anos
#> [1] 3
#> 
DemBas_proyeccion_lineal(1000, anos_proyeccion = 3,
                         tasa_crecimiento = 0.02, metodo = "logistico", K = 5000)
#> $datos_base
#> [1] 1000
#> 
#> $proyecciones
#>   ano poblacion
#> 1   1  1016.096
#> 2   2  1032.384
#> 3   3  1048.865
#> 
#> $metodo
#> [1] "logistico"
#> 
#> $tasa_crecimiento
#> [1] 0.02
#> 
#> $anos
#> [1] 3
#> 
```
