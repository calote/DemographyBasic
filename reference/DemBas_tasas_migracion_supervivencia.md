# Tasas específicas de migración neta por edad entre dos censos

Estimación intercensal de la población esperada en cada grupo de edad
mediante probabilidades perspectivas de supervivencia y de las tasas
específicas anualizadas de migración neta, siguiendo el método del
ejercicio E6.2 (Guadalajara y Cuenca, 1991-2001).

## Usage

``` r
DemBas_tasas_migracion_supervivencia(
  P91,
  P01,
  Nac,
  Sx,
  momentos = c(10/12, 11/12),
  anios = 10
)
```

## Arguments

- P91:

  Vector numérico con la población por grupo de edad en el primer censo
  (longitud G \>= 2).

- P01:

  Vector numérico con la población por grupo de edad en el segundo censo
  (misma longitud que \`P91\`).

- Nac:

  Vector numérico con los nacimientos de cada año natural comprendido
  entre los dos censos, incluidos los años extremos (longitud \>= 3).

- Sx:

  Vector numérico de longitud G con las probabilidades de supervivencia:
  \`Sx\[1\]\` de los nacidos hasta el primer grupo, \`Sx\[k\]\` de
  \`P91\[k-1\]\` al grupo \`k\` en 2001, y \`Sx\[G\]\` de los dos grupos
  mayores de 1991 al grupo abierto final.

- momentos:

  Vector numérico de longitud 2 con las fracciones de los nacimientos
  del primer y del último año que corresponden al intercensal.

- anios:

  Duración del intercensal en años (escalar positivo; 10 en el ejemplo
  1991-2001).

## Value

Lista con \`nacimientos_ajustados\` (\`N_adj\`), \`tabla\` (data.frame
con \`grupo\`, \`P_esp\`, \`SM\`, \`P_media\` y \`tasa\`, en tantos por
mil y año), \`SM\` (vector numérico de saldos) y \`tasa\` (vector
numérico de tasas).

## Details

\*\*Criterio de los nacimientos y del primer grupo de edad.\*\* Los
nacimientos anuales \`Nac\` se ajustan al periodo real comprendido entre
ambos censos: \`N_adj = momentos\[1\] \* Nac\[1\] +
sum(Nac\[2:(m-1)\]) + momentos\[2\] \* Nac\[m\]\`, donde \`m =
length(Nac)\` y \`momentos\[1\]\`, \`momentos\[2\]\` son las fracciones
de los años extremos incluidas en el intercensal (p. ej. \`c(10/12,
10/12)\` para censos de 1-3-1991 y 1-11-2001). La población esperada del
\*\*primer grupo\*\* (0-9 años) es \`P_esp\[1\] = N_adj \* Sx\[1\]\`:
los nacimientos ajustados, incluida la proporción \`momentos\[2\]\` del
último año, se reducen por la probabilidad de supervivencia de los
nacidos \`Sx\[1\]\`. En el resto de grupos cerrados \`k = 2, ..., G-1\`
se aplica la supervivencia de la cohorte diez años menor: \`P_esp\[k\] =
P91\[k-1\] \* Sx\[k\]\`; en el grupo abierto final se agrupan los dos
grupos más antiguos de 1991: \`P_esp\[G\] = (P91\[G-1\] + P91\[G\]) \*
Sx\[G\]\`.

El saldo es \`SM = P01 - P_esp\` y la tasa específica anualizada es
\`tasa = (SM / anios) / P_media \* 1000\`, con \`P_media =
(cohorte_inicial + P01) / 2\`, donde \`cohorte_inicial\` es \`N_adj\` en
el primer grupo, \`P91\[k-1\]\` en los cerrados y \`P91\[G-1\] +
P91\[G\]\` en el abierto (denominador de cohorte, no de grupo
calendario).

## Examples

``` r
#Guadalajara 1991-2001 (E6.2): censos de 1-3-1991 y 1-11-2001
P91 <- c(15379, 20770, 22428, 19771, 14549, 15415, 18171, 12046, 7064)
P01 <- c(17200, 18576, 25470, 29563, 24385, 16934, 15969, 16234, 8620)
Nac <- c(1359, 1448, 1384, 1358, 1413, 1426, 1454, 1471, 1588, 1773, 1740)
Sx <- c(0.9956, 0.9980, 0.9949, 0.9914, 0.9843,
        0.9670, 0.9252, 0.8166, 0.3985)
r <- DemBas_tasas_migracion_supervivencia(P91, P01, Nac, Sx,
                                          momentos = c(10/12, 10/12))
round(r$tabla$tasa, 2)
#> [1]  8.29 19.01 20.79 28.19 22.30 18.20 10.88  8.11  7.25
```
