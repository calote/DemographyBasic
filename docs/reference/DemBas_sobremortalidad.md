# Cociente de sobremortalidad masculina

Cociente por edad entre la tasa especifica de mortalidad de los hombres
y la de las mujeres, \\SM_x = m_x^H / m_x^M\\. Un valor superior a 1
indica mayor mortalidad masculina; valores inferiores a 1 indican
ventaja masculina.

## Usage

``` r
DemBas_sobremortalidad(mx_h, mx_m, por_mil = FALSE)
```

## Arguments

- mx_h:

  Vector numerico con las tasas de mortalidad masculinas por edad, en
  tanto por uno o en por mil (misma escala que \`mx_m\`).

- mx_m:

  Vector numerico con las tasas de mortalidad femeninas por edad,
  estrictamente positivas y de la misma longitud que \`mx_h\`.

- por_mil:

  Logico. Si \`TRUE\`, devuelve \`100 \* mx_h / mx_m\`; si \`FALSE\`
  (por defecto), \`mx_h / mx_m\`.

## Value

Vector numerico sin nombres con el cociente de sobremortalidad en cada
edad.

## Details

El resultado es adimensional (por defecto) y se devuelve sin nombres. El
argumento \`por_mil\` se mantiene por homogeneidad con el resto del
paquete: cuando es \`TRUE\` el cociente se multiplica por 100,
expresandose como porcentaje respecto a la mortalidad femenina (no por
1000).

## Examples

``` r
DemBas_sobremortalidad(c(0.00315, 0.00025), c(0.00270, 0.00020))
#> [1] 1.166667 1.250000
DemBas_sobremortalidad(c(0.00315, 0.00025), c(0.00270, 0.00020),
                       por_mil = TRUE)
#> [1] 116.6667 125.0000
```
