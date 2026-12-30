# Calcula el índice sintético de nupcialidad (ISNup)

Suma de las tasas específicas femeninas de nupcialidad por mil,
multiplicada por la amplitud de los grupos de edad: \\ISNup = a \cdot
\sum_x 1000 \cdot M_x / P_x\\. Se interpreta como el número ficticio de
matrimonios que contraerían 1000 mujeres a lo largo de su vida bajo el
calendario de nupcialidad del período.

## Usage

``` r
DemBas_dem_ISNup_t(M_x_t, PobFem_x_t, amplitud = 5)
```

## Arguments

- M_x_t:

  Vector numérico con los matrimonios de mujeres por grupo de edad x en
  el período t.

- PobFem_x_t:

  Vector numérico con la población femenina media por grupo de edad x.
  Debe tener la misma longitud que \`M_x_t\` o ser escalar.

- amplitud:

  Número positivo con la amplitud en años de los grupos de edad (5 para
  grupos quinquenales, 1 para edades simples).

## Value

Un número con el ISNup en tantos por mil.

## Examples

``` r
DemBas_dem_ISNup_t(c(2369, 11423, 7682), c(201592, 196245, 186698),
                   amplitud = 5)
#> [1] 555.5299
```
