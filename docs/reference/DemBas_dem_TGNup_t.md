# Calcula la tasa general de nupcialidad (TGNup)

Relación entre los matrimonios del período y la población de 15 y más
años, expresada en matrimonios por cada 1000 personas en edad legal para
contraer matrimonio. El denominador es \`Pob15plus_t\` si se
proporciona; en su defecto se calcula como \`PobMedia_t - PobMen15_t\`,
obteniendo \`PobMedia_t\` de \`pob_ini\` y \`pob_fin\` si hiciera falta.

## Usage

``` r
DemBas_dem_TGNup_t(
  M_t,
  PobMedia_t = NULL,
  PobMen15_t = NULL,
  Pob15plus_t = NULL,
  pob_ini = NULL,
  pob_fin = NULL
)
```

## Arguments

- M_t:

  Valor o vector numérico con el número de matrimonios en el período t.

- PobMedia_t:

  Valor o vector numérico opcional con la población media total, usado
  solo si no se da \`Pob15plus_t\`.

- PobMen15_t:

  Valor o vector numérico opcional con la población media menor de 15
  años, usado para obtener la población de 15 y más años cuando no se da
  \`Pob15plus_t\`.

- Pob15plus_t:

  Valor o vector numérico opcional con la población media de 15 y más
  años; tiene prioridad sobre las demás formas de obtener el
  denominador.

- pob_ini:

  Valor o vector numérico opcional con la población al inicio del
  período, usado para calcular \`PobMedia_t\` si no se da ni
  \`Pob15plus_t\` ni \`PobMedia_t\`.

- pob_fin:

  Valor o vector numérico opcional con la población al final del
  período, usado junto a \`pob_ini\` en el mismo caso.

## Value

Valor o vector numérico con la TGNup en tantos por mil.

## Examples

``` r
DemBas_dem_TGNup_t(M_t = 216149, Pob15plus_t = 36440417)
#> [1] 5.931573
DemBas_dem_TGNup_t(M_t = 216149, PobMedia_t = 42640220, PobMen15_t = 6199803)
#> [1] 5.931573
DemBas_dem_TGNup_t(M_t = 216149, PobMen15_t = 6199803,
                   pob_ini = 42600000, pob_fin = 42680440)
#> [1] 5.931573
```
