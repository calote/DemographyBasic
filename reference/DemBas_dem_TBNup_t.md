# Calcula la tasa bruta de nupcialidad (TBNup)

Relación entre los matrimonios ocurridos en el período y la población
media total, expresada en matrimonios por cada 1000 habitantes:
\\TBNup_t = 1000 \cdot M_t / \bar P_t\\. La población media puede
facilitarse directamente o calcularse a partir de la población inicial y
final con \[DemBas_pob_media_t()\].

## Usage

``` r
DemBas_dem_TBNup_t(M_t, PobMedia_t = NULL, pob_ini = NULL, pob_fin = NULL)
```

## Arguments

- M_t:

  Valor o vector numérico con el número de matrimonios en el período t.

- PobMedia_t:

  Valor o vector numérico opcional con la población media en el
  período t. Si es \`NULL\` se calcula con \`pob_ini\` y \`pob_fin\`.

- pob_ini:

  Valor o vector numérico opcional con la población al inicio del
  período, usado solo si \`PobMedia_t\` es \`NULL\`.

- pob_fin:

  Valor o vector numérico opcional con la población al final del
  período, usado solo si \`PobMedia_t\` es \`NULL\`.

## Value

Valor o vector numérico con la TBNup en tantos por mil.

## Examples

``` r
DemBas_dem_TBNup_t(M_t = 216149, PobMedia_t = 42640220)
#> [1] 5.069134
DemBas_dem_TBNup_t(M_t = 216149, pob_ini = 42600000, pob_fin = 42680440)
#> [1] 5.069134
```
