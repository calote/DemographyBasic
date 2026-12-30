# Calcula la población media de un período a partir de los extremos

Media aritmética de la población al inicio y al final del período,
\\\bar P = (P\_{\mathrm{ini}} + P\_{\mathrm{fin}})/2\\. Es el
denominador habitual de las tasas brutas de nupcialidad y de otros
eventos.

## Usage

``` r
DemBas_pob_media_t(pob_ini, pob_fin)
```

## Arguments

- pob_ini:

  Valor o vector numérico con la población al inicio del período.

- pob_fin:

  Valor o vector numérico con la población al final del período. Debe
  tener la misma longitud que \`pob_ini\` o ser escalar.

## Value

Valor o vector numérico con la población media.

## Examples

``` r
DemBas_pob_media_t(42600000, 42700000)
#> [1] 42650000
DemBas_pob_media_t(c(1000, 2000), c(1100, 2200))
#> [1] 1050 2100
```
