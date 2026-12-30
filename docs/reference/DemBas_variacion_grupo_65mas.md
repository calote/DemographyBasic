# Variacion del grupo de 65 y mas anos por entrada de cohorte

Proyecta el stock de 65 y mas anos de un ano al siguiente segun la
ecuacion de balance del ejercicio E7.3 de los apuntes:

\$\$P\_{65+}^{t+1} = P\_{64}^{t} + P\_{65+}^{t} - d\_{t,t+1}^{64+} +
SM\_{t,t+1}^{64+}\$\$

donde \`entradas_65\` es P64(t) (los que cumplen 65 anos durante el ano
t), \`p65mas\` es P65+(t), \`defunciones\` son d(t, t+1) del grupo 64+ y
\`saldo_mig\` es SM(t, t+1) del grupo 64+. Si no se facilitan
defunciones ni saldo migratorio se toman como cero. La cohorte entrante
a 1 de enero de \`anio\` es \`cohorte_65 = anio - 65 - 1\` (1932 en
1998, ..., 1939 en 2005): el desplome de las generaciones 1937-1939,
nacidas durante la Guerra Civil, explica la desaceleracion del
crecimiento de los 65+ a partir de 2003.

## Usage

``` r
DemBas_variacion_grupo_65mas(
  anios,
  p65mas,
  entradas_65,
  defunciones = NULL,
  saldo_mig = NULL
)
```

## Arguments

- anios:

  Vector numerico de anos iniciales \`t\` de cada intervalo \`(t,
  t+1)\`.

- p65mas:

  Vector numerico de la misma longitud: P65+(t) a 1 de enero de cada
  \`anio\` (no negativo).

- entradas_65:

  Vector numerico de la misma longitud: P64(t), efectivo de la cohorte
  que entra en 65+ durante el ano \`t\` (no negativo).

- defunciones:

  Vector numerico opcional: defunciones de 64 y mas anos en \`(t,
  t+1)\`; \`NULL\` o escalar se reciclan a cero o al valor dado.

- saldo_mig:

  Vector numerico opcional: saldo migratorio del grupo 64+ en \`(t,
  t+1)\`; \`NULL\` equivale a cero y admite valores negativos.

## Value

Data.frame con \`anio\`, \`poblacion_esperada\` (P65+(t+1)),
\`crecimiento\` (\`poblacion_esperada - p65mas\`) y \`cohorte_65\`
(\`anio - 65 - 1\`).

## Examples

``` r
## E7.3: primer intervalo, con defunciones ajustadas para cuadrar el padron
DemBas_variacion_grupo_65mas(1998:2000,
  p65mas = c(6503770, 6739561, 6842142),
  entradas_65 = c(437983, 442653, 424920),
  defunciones = c(202192, 340072, 229509))
#>   anio poblacion_esperada crecimiento cohorte_65
#> 1 1998            6739561      235791       1932
#> 2 1999            6842142      102581       1933
#> 3 2000            7037553      195411       1934
```
