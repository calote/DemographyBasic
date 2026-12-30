# Primera edad en que una tasa supera un umbral

Localiza la primera edad \`\>= desde\` en la que la tasa \`mx\` excede
estrictamente \`umbral\`, ignorando los valores \`NA\`. Util, por
ejemplo, para encontrar la primera edad adulta cuya tasa de mortalidad
supera la de la edad 0.

## Usage

``` r
DemBas_cruce_tasa(edades, mx, umbral, desde = 0)
```

## Arguments

- edades:

  Vector numerico con las edades (o marcas de edad) asociadas a \`mx\`.

- mx:

  Vector numerico con las tasas, de la misma longitud que \`edades\`.

- umbral:

  Numero finito que debe ser superado (\`mx \> umbral\`).

- desde:

  Edad minima a partir de la cual se busca el cruce. Por defecto 0.

## Value

La menor edad que cumple \`edades \>= desde\` y \`mx \> umbral\`, o
\`NA_real\_\` si no se supera el umbral.

## Examples

``` r
mx <- c(9.12, 0.85, 0.50, 9.74)
DemBas_cruce_tasa(0:3, mx, umbral = 9.12, desde = 1)
#> [1] 3
DemBas_cruce_tasa(0:3, mx, umbral = 50)
#> [1] NA
```
