# Tabla de vida completa de un tramo no cerrado

Construye la tabla de vida completa de un tramo de edades simples cuyo
ultimo grupo \*\*no es abierto\*\*: se facilitan \`L_ult\` y \`T_ult\`
y, por tanto, no se fuerza \`q_ult = 1\` ni \`L_ult = l_ult / Mx_ult\`.

## Usage

``` r
DemBas_tablavida_completa_tramo(
  Mx,
  L_ult,
  T_ult,
  l0 = 1e+05,
  f0 = 0.3,
  f1 = 0.4,
  edades = NULL
)
```

## Arguments

- Mx:

  Vector numerico con las tasas centralizadas de mortalidad por edad
  simple, en tanto por uno (no por mil), de longitud \>= 3.

- L_ult:

  Valor numerico no negativo con las personas-ano vividas en la ultima
  edad del tramo.

- T_ult:

  Valor numerico no negativo con el tiempo por vivir a la ultima edad
  del tramo.

- l0:

  Radix de la tabla. Por defecto 100000.

- f0:

  Fraccion de ano vivido en la edad 0 (coeficiente de Greville). Por
  defecto 0.3.

- f1:

  Fraccion de ano vivido en la edad 1. Por defecto 0.4.

- edades:

  Vector opcional con las etiquetas de edad, de la misma longitud que
  \`Mx\`. Por defecto \`0:(length(Mx) - 1)\` como caracter.

## Value

Tibble con columnas \`Edad\`, \`Mx1000\`, \`qx\`, \`px\`, \`lx\`,
\`dx\`, \`Lx\`, \`Tx\` y \`ex\`.

## Details

Se aplica \\q_x = 2 M_x / (2 + M_x)\\ en todas las filas, \\p_x = 1 -
q_x\\, \\l\_{x+1} = l_x p_x\\ hacia delante desde \`l0\`, \\d_x = l_x
q_x\\, \\L_0 = f_0 l_0 + (1 - f_0) l_1\\, \\L_1 = f_1 l_1 + (1 - f_1)
l_2\\, \\L_x = (l_x + l\_{x+1})/2\\ en el resto de filas intermedias,
\\L\_{ult} = L\\ult\\, \\T\_{ult} = T\\ult\\ y \\T_x = T\_{x+1} + L_x\\
hacia atras. Finalmente \\e_x = T_x / l_x\\.

## Examples

``` r
Mx <- c(1769, 143, 101, 88, 69) / c(117724, 121143, 125743, 129258, 137559)
DemBas_tablavida_completa_tramo(Mx, L_ult = 98209, T_ult = 6562207)
#> # A tibble: 5 × 9
#>   Edad  Mx1000       qx    px      lx     dx     Lx       Tx    ex
#>   <chr>  <dbl>    <dbl> <dbl>   <dbl>  <dbl>  <dbl>    <dbl> <dbl>
#> 1 0     15.0   0.0149   0.985 100000  1491.  98956. 6956234.  69.6
#> 2 1      1.18  0.00118  0.999  98509.  116.  98439. 6857279.  69.6
#> 3 2      0.803 0.000803 0.999  98392.   79.0 98353. 6758840.  68.7
#> 4 3      0.681 0.000681 0.999  98313.   66.9 98280. 6660487.  67.7
#> 5 4      0.502 0.000501 0.999  98246.   49.3 98209  6562207   66.8
```
