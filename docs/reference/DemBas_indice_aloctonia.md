# Índice de aloctonía

Proporción (en porcentaje) de la población residente que ha nacido fuera
del territorio de residencia, según el criterio de Campoamargo: \`IA =
100 \* Nacidos_fuera / P_total\`. Es vectorial, de modo que permite
comparar un país y sus distritos o comarcas en una sola llamada.

## Usage

``` r
DemBas_indice_aloctonia(P_total, Nacidos_fuera)
```

## Arguments

- P_total:

  Población total residente (escalar o vector numérico positivo).

- Nacidos_fuera:

  Población nacida fuera del territorio (misma longitud que \`P_total\`,
  o escalar).

## Value

Vector numérico con el índice de aloctonía en porcentaje.

## Examples

``` r
#Espana, Censo de 2001 (E6.3)
DemBas_indice_aloctonia(40847371, 2172201)
#> [1] 5.317848
#Varios distritos de Madrid
DemBas_indice_aloctonia(c(123725, 132893),
                        c(24180, 15454))
#> [1] 19.54334 11.62890
```
