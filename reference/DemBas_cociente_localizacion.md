# Cociente de localizacion

Cociente entre la proporcion de un subconjunto en una region y la misma
proporcion en el conjunto nacional, \\CL_i = (p\_{i} / P\_{i}) / (\sum p
/ \sum P)\\. Valores mayores que 1 indican concentracion superior a la
media.

## Usage

``` r
DemBas_cociente_localizacion(
  pob_regional,
  pob_nacional,
  total_regional = NULL,
  total_nacional = NULL
)
```

## Arguments

- pob_regional:

  Vector numerico no negativo con el subconjunto regional (por ejemplo
  licenciados universitarios por CCAA).

- pob_nacional:

  Vector numerico no negativo con el total regional de referencia (por
  ejemplo ocupados por CCAA), de la misma longitud que \`pob_regional\`.

- total_regional:

  Total del subconjunto a escala nacional. Si es \`NULL\`, se calcula
  como \`sum(pob_regional)\`.

- total_nacional:

  Total de la poblacion de referencia a escala nacional. Si es \`NULL\`,
  se calcula como \`sum(pob_nacional)\`.

## Value

Vector numerico de cocientes de localizacion, de la misma longitud que
\`pob_regional\` (conserva sus nombres si los tiene).

## Details

Por defecto los totales se calculan como \`sum(pob_regional)\` y
\`sum(pob_nacional)\`. Si se facilitan explicitamente (por ejemplo los
totales nacionales publicados), deben ser escalares positivos. Es
vectorial sobre regiones.

## Examples

``` r
lic <- c(204380, 415451)
ocu <- c(2500360, 2445701)
DemBas_cociente_localizacion(lic, ocu)
#> [1] 0.6522619 1.3555097
DemBas_cociente_localizacion(lic, ocu, 1675851, 16329713)
#> [1] 0.7964876 1.6552348
```
