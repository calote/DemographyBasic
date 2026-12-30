# Calcula la edad media al primer matrimonio (EMNup de solteros)

Media ponderada de las marcas de edad por los matrimonios de solteros:
\\EMNup\_{solt} = \sum_x (x + 0,5) M\_{solt,x} / \sum_x M\_{solt,x}\\,
excluyendo los extremos abiertos (\`\<15\`, \`60+\`, etc.) para los que
no puede asignarse una marca de edad fiable. Las marcas pueden
facilitarse como edades exactas (\`edades_x\`) o derivarse de etiquetas
de grupo (\`etiquetas_x\`) mediante
\[DemBas_dem_EdadMedia_abiertos_t()\].

## Usage

``` r
DemBas_dem_EMNup_solt_t(
  M_solt_x_t,
  etiquetas_x = NULL,
  edades_x = NULL,
  excluir_abiertos = TRUE,
  punto_medio = 0.5
)
```

## Arguments

- M_solt_x_t:

  Vector numérico con los matrimonios de solteros por grupo de edad o
  por edad exacta.

- etiquetas_x:

  Vector opcional de etiquetas de edad, de la misma longitud que
  \`M_solt_x_t\`. Se usa cuando \`edades_x\` es \`NULL\`.

- edades_x:

  Vector numérico opcional con las edades exactas de origen de los
  matrimonios; las marcas se calculan como \`edades_x + punto_medio\` y
  se excluyen los valores \`NA\` o no finitos. Tiene prioridad sobre
  \`etiquetas_x\`.

- excluir_abiertos:

  Lógico de longitud uno que se pasa a
  \[DemBas_dem_EdadMedia_abiertos_t()\] cuando se usan \`etiquetas_x\`.

- punto_medio:

  Número finito que se suma a la edad o marca de clase (por defecto
  0,5).

## Value

Un número con la edad media al primer matrimonio en años.

## Examples

``` r
DemBas_dem_EMNup_solt_t(c(22, 108, 229), edades_x = c(15, 16, 17))
#> [1] 17.0766
DemBas_dem_EMNup_solt_t(c(22, 108, 229, 338),
                        etiquetas_x = c("15", "16", "17", "60+"))
#> [1] 17.0766
```
