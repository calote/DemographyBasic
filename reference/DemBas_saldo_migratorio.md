# Saldo migratorio por la ecuación compensatoria

Estima el saldo migratorio (emigrantes menos inmigrantes, con signo
positivo cuando la inmigración supera a la emigración) a partir de dos
censos o padrones y del movimiento natural de la población: \`SM =
(P_fin - P_inicio) - (Nac - Def)\`, donde \`P_fin - P_inicio\` es el
crecimiento total y \`Nac - Def\` el crecimiento natural. La tasa neta
de migración anualizada se calcula con
[`DemBas_dem_TasaBruta_t`](https://DemographyBasic.github.io/reference/DemBas_dem_TasaBruta_t.md)(\`SM
/ anios\`, \`(P_inicio + P_fin) / 2\`), es decir, tantos por mil y año
sobre la población media del periodo.

## Usage

``` r
DemBas_saldo_migratorio(P_inicio, P_fin, Nac, Def, anios = 1)
```

## Arguments

- P_inicio:

  Población residente al inicio del periodo (escalar o vector numérico).

- P_fin:

  Población residente al final del periodo (misma longitud que
  \`P_inicio\`, o escalar).

- Nac:

  Nacimientos ocurridos durante el periodo.

- Def:

  Defunciones ocurridas durante el periodo.

- anios:

  Duración del periodo en años (escalar positivo; por defecto 1, para
  periodos anuales; 4 para el cuatrienio 2000-2004).

## Value

Lista de cuatro vectores numéricos de la misma longitud:

- saldo:

  Saldo migratorio total del periodo, \`SM\`.

- tasa_neta:

  Tasa de migración neta anualizada, por cada 1000 habitantes y año
  (\`sm\`).

- crecimiento_natural:

  \`Nac - Def\`.

- crecimiento_total:

  \`P_fin - P_inicio\`.

## Examples

``` r
#Cuatrienio 2000-2004, Espana (Cuadro 1 del tema 6)
r <- DemBas_saldo_migratorio(40499791, 43197684,
                             Nac = sum(c(397632, 406380, 418846, 441881)),
                             Def = sum(c(360391, 360131, 368618, 384828)),
                             anios = 4)
r$saldo
#> [1] 2507122
round(r$tasa_neta, 2)
#> [1] 14.98
```
