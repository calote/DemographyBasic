# Proporción de niñas entre los nacimientos (sex ratio al nacimiento)

Calcula la proporción de nacimientos femeninos sobre el total de
nacimientos del período. Admite dos vías equivalentes: a partir de los
efectivos de nacimientos por grupo de edad de la madre (\`sum(vNacF_x_t)
/ sum(vNacTot_x_t)\`), o a partir de las tasas específicas de fecundidad
femeninas y totales (\`sum(vTEFf_x_t) / sum(vTEF_x_t)\`), pues el
denominador común de población femenina se cancela al tomar el cociente.

## Usage

``` r
DemBas_dem_SexRatioNacimiento_t(
  vNacF_x_t,
  vNacTot_x_t = NULL,
  vTEFf_x_t = NULL,
  vTEF_x_t = NULL
)
```

## Arguments

- vNacF_x_t:

  Vector numérico con el número de nacimientos de niñas por grupo de
  edad de la madre en el período t. En la vía de tasas específicas no se
  necesita (puede omitirse o pasarse como \`NULL\`).

- vNacTot_x_t:

  Vector numérico opcional con el total de nacimientos (niñas y niños)
  por grupo de edad de la madre en el período t. Debe tener la misma
  longitud que \`vNacF_x_t\`. Si se proporciona, tiene prioridad sobre
  los argumentos de tasas.

- vTEFf_x_t:

  Vector numérico opcional con las tasas específicas de fecundidad de
  nacimientos femeninos por grupo de edad (en tantos por mil, o en
  cualquier unidad coherente con \`vTEF_x_t\`).

- vTEF_x_t:

  Vector numérico opcional con las tasas específicas de fecundidad
  totales por grupo de edad, en las mismas unidades que \`vTEFf_x_t\`.

## Value

Valor numérico único con la proporción de niñas sobre el total de
nacimientos (tanto por uno, habitualmente cercano a 0,485).

## Examples

``` r
# Vía de efectivos de nacimientos (España, 1999)
nac_f <- c(5338, 18909, 53405, 71612, 30117, 4368, 170)
nac_tot <- c(11198, 39084, 109707, 148163, 61726, 8878, 355)
DemBas_dem_SexRatioNacimiento_t(nac_f, nac_tot)
#> [1] 0.4851323

# Vía de tasas específicas de fecundidad (mismo resultado)
pob_muj <- c(1338571.5, 1630170.5, 1635130.5, 1631330,
             1563653.5, 1415467, 1253564)
DemBas_dem_SexRatioNacimiento_t(
  vTEFf_x_t = 1000 * nac_f / pob_muj,
  vTEF_x_t = 1000 * nac_tot / pob_muj
)
#> [1] 0.4851192
```
