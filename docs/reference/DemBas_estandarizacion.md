# Estandarización directa e indirecta de tasas

Calcula tasas comparables entre dos poblaciones eliminando el efecto de
sus estructuras de edad:

- Directa (población tipo)::

  se aplican las tasas específicas de la población de estudio a la
  estructura tipo: defunciones esperadas = suma_i r_i(estudio) \*
  P_i(tipo) y tasa estandarizada = defunciones esperadas / P(tipo).

- Indirecta (tasas tipo, SMR)::

  se aplican las tasas tipo a la población de estudio: defunciones
  esperadas = suma_i r_i(tipo) \* P_i(estudio) y SMR = defunciones
  observadas / defunciones esperadas. La tasa estandarizada indirecta es
  SMR x tasa bruta tipo.

## Usage

``` r
DemBas_estandarizacion(
  datos,
  metodo = c("directa", "indirecta"),
  por_mil = FALSE,
  tbm_tipo = NULL,
  def_obs_total = NULL
)
```

## Arguments

- datos:

  Data.frame con una fila por grupo de edad y columnas:

  edad

  :   Grupo de edad (puede ser texto).

  pob_tipo

  :   Población tipo por edad.

  tasa_tipo

  :   Tasa específica de la población tipo (tanto por uno).

  pob_estudio

  :   Población de estudio por edad.

  tasa_estudio

  :   (Método directo) Tasa específica de la población de estudio (tanto
      por uno).

  def_estudio

  :   (Método indirecto) Defunciones observadas en la población de
      estudio. Si falta, se calcula como \`tasa_estudio \*
      pob_estudio\`.

- metodo:

  \`"directa"\` o \`"indirecta"\`.

- por_mil:

  Lógico: expresar las tasas del resultado en tantos por mil (1000) en
  vez de tanto por uno.

- tbm_tipo:

  Opcional: tasa bruta conocida de la población tipo, en tanto por uno
  (o multiplicada por \`1000\` si \`por_mil = TRUE\`). En el método
  indirecto permite imponer una TBM publicada (p. ej. 9,5 ‰ para
  EEUU 1960) en lugar de calcularla a partir de \`tasa_tipo\`.

- def_obs_total:

  Opcional: total de defunciones observadas en la población de estudio,
  cuando no se dispone de \`def_estudio\` por grupo de edad (método
  indirecto).

## Value

Lista con \`tabla\` (data.frame por edad con defunciones esperadas),
\`tasa_estandarizada\`, \`tasa_bruta_tipo\`, \`tasa_bruta_estudio\`,
\`indice_comparativo\` (100 = la de referencia) y, en indirecta, \`smr\`
y \`defunciones_esperadas\`.

## Examples

``` r
## Ejemplo mínimo con tres grupos de edad
d <- data.frame(
  edad = c("0-39", "40-64", "65 y mas"),
  pob_tipo = c(50000, 30000, 20000),
  tasa_tipo = c(0.001, 0.005, 0.040),
  pob_estudio = c(30000, 30000, 40000),
  tasa_estudio = c(0.0012, 0.006, 0.045))
DemBas_estandarizacion(d, metodo = "directa", por_mil = TRUE)
#> $metodo
#> [1] "directa"
#> 
#> $tabla
#>       edad pob_tipo tasa_tipo pob_estudio tasa_estudio def_estudio
#> 1     0-39    50000     0.001       30000       0.0012          36
#> 2    40-64    30000     0.005       30000       0.0060         180
#> 3 65 y mas    20000     0.040       40000       0.0450        1800
#>   def_esperadas
#> 1            60
#> 2           180
#> 3           900
#> 
#> $defunciones_esperadas
#> [1] 1140
#> 
#> $tasa_estandarizada
#> [1] 11.4
#> 
#> $tasa_bruta_tipo
#> [1] 10
#> 
#> $tasa_bruta_tipo_calculada
#> [1] 10
#> 
#> $tasa_bruta_estudio
#> [1] 20.16
#> 
#> $indice_comparativo
#> [1] 114
#> 
#> $smr
#> [1] NA
#> 
DemBas_estandarizacion(d, metodo = "indirecta", por_mil = TRUE)
#> $metodo
#> [1] "indirecta"
#> 
#> $tabla
#>       edad pob_tipo tasa_tipo pob_estudio tasa_estudio def_estudio
#> 1     0-39    50000     0.001       30000       0.0012          36
#> 2    40-64    30000     0.005       30000       0.0060         180
#> 3 65 y mas    20000     0.040       40000       0.0450        1800
#>   def_esperadas def_observadas
#> 1            30             36
#> 2           150            180
#> 3          1600           1800
#> 
#> $defunciones_esperadas
#> [1] 1780
#> 
#> $tasa_estandarizada
#> [1] 11.32584
#> 
#> $tasa_bruta_tipo
#> [1] 10
#> 
#> $tasa_bruta_tipo_calculada
#> [1] 10
#> 
#> $tasa_bruta_estudio
#> [1] 20.16
#> 
#> $indice_comparativo
#> [1] 113.2584
#> 
#> $smr
#> [1] 1.132584
#> 
```
