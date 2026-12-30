# Calcula tasas específicas de nupcialidad por edad y sexo (TENup)

Tasa específica por mil para cada grupo de edad y sexo: \\TENup\_{s,x,t}
= 1000 \cdot M\_{s,x,t} / P\_{s,x,t}\\. Con \`solteros = TRUE\` los
datos se interpretan como primeros matrimonios sobre la población de
solteros; ésto únicamente cambia la etiqueta semántica del cálculo, no
la fórmula.

## Usage

``` r
DemBas_dem_TENup_t(M_sx_t, Pob_sx_t, solteros = FALSE)
```

## Arguments

- M_sx_t:

  Valor o vector numérico con los matrimonios por edad y sexo en el
  período t (o los primeros matrimonios si \`solteros = TRUE\`).

- Pob_sx_t:

  Valor o vector numérico con la población media por edad y sexo (o la
  población de solteros si \`solteros = TRUE\`). Debe tener la misma
  longitud que \`M_sx_t\` o ser escalar.

- solteros:

  Lógico de longitud uno. \`TRUE\` indica que el cociente se refiere a
  primeros matrimonios sobre solteros; no modifica el valor devuelto.

## Value

Vector numérico con las tasas específicas por 1000 personas.

## Examples

``` r
DemBas_dem_TENup_t(c(13795, 19438), c(369846, 351297))
#> [1] 37.29931 55.33210
DemBas_dem_TENup_t(c(13738, 19228), c(369846, 351297), solteros = TRUE)
#> [1] 37.14519 54.73431
```
