# Indicadores derivados de una matriz de migraciones

Amplía
[`DemBas_matriz_migracion`](https://DemographyBasic.github.io/reference/DemBas_matriz_migracion.md)
con los indicadores territoriales y de corrientes que requieren
población, calculados a partir de una matriz cuadrada \`M\` de flujos
origen (filas) x destino (columnas), con la diagonal de permanecientes.

## Usage

``` r
DemBas_indicadores_matriz_migracion(
  M,
  P91 = NULL,
  P01 = NULL,
  Nac = NULL,
  Exterior = NULL,
  anios = 10
)
```

## Arguments

- M:

  Matriz cuadrada numérica con \`rownames\` = orígenes y \`colnames\` =
  destinos en el mismo orden; la diagonal son los permanecientes.

- P91:

  Vector numérico con nombre (o en el orden de \`rownames(M)\`) de la
  población al inicio del periodo.

- P01:

  Vector numérico con nombre (o en el orden de \`colnames(M)\`) de la
  población al final del periodo; si se omite, se usa \`P91\`.

- Nac:

  Vector opcional de nacimientos por territorio. Se valida y conserva
  como metadatos, pero no interviene en las fórmulas de los indicadores
  (los nacidos durante el intercensal se excluyen mediante
  \`Exterior\`).

- Exterior:

  Vector numérico con nombre por territorio (o en el orden de los
  territorios) con los flujos de columna procedentes del exterior o no
  aplicables que deben restarse para obtener \`I\`.

- anios:

  Duración del periodo en años (escalar positivo; 10 por defecto para el
  intercensal 1991-2001).

## Value

Lista con \`territorios\` (vector de nombres), \`indicadores\`
(data.frame por territorio), \`totales\` (\`E_total\`, \`I_total\`,
\`P_total\`, \`e_total\`, \`i_total\`, \`SM_total\`) y \`corrientes\`
(data.frame con una fila por par ordenado \`i != j\` y columnas
\`origen\`, \`destino\`, \`M_ij\`, \`M_ji\`, \`mE\`, \`mI\`, \`TBI\`,
\`TNI\`, \`IC\`).

## Details

\*\*Indicadores por territorio\*\* (para cada territorio \`j\`, con
\`d_j = M\[j, j\]\`):

- Emigrantes e inmigrantes:

  \`E = rowSums(M) - diag(M)\`; \`I = col_tot - diag(M) - Exterior\`,
  donde \`col_tot\` es \`P01\` si se proporciona y \`colSums(M)\` en
  caso contrario, y \`Exterior\` es un vector con nombre por destino de
  los flujos no interterritoriales (p. ej. «No es aplicable»: nacidos
  durante el intercensal) que deben deducirse de las columnas; si no se
  da, se resta 0.

- Saldo e intercambio:

  \`SM = I - E\`; \`intercambio = E + I\`.

- Proporciones:

  \`prop_emigracion = 100 \* E / P91\`; \`prop_inmigracion = 100 \* I /
  P01\` (o sobre \`P91\` si falta \`P01\`).

- Tasas anualizadas (por mil):

  \`e = 1000 \* (E / anios) / P91\`, \`i = 1000 \* (I / anios) / P91\`
  (población inicial de referencia); \`P_media = (P91 + P01) / 2\` (o
  \`P91\` si falta \`P01\`); \`mb = 1000 \* (E + I) / (anios \*
  P_media)\` (tasa bruta de intercambio) y \`mn = 1000 \* SM / (anios \*
  P_media)\` (tasa neta).

- Efectividad:

  \`100 \* abs(SM) / (E + I)\` (0 si no hay intercambio).

- Índice de atracción:

  \`PI = (I / I_total) / (P91 / P_total)\`, cuota de inmigrantes
  respecto a la cuota de población; equivale a \`i / i_total\` con
  \`i_total = 1000 \* (I_total / anios) / P_total\`.

- Índice de migración diferencial:

  \`d = e / e_total - 1\`, con \`e_total = 1000 \* (E_total / anios) /
  P_total\`.

\`E_total = sum(E)\`, \`I_total = sum(I)\` y \`P_total = sum(P91)\` (o
\`sum(P01)\` si falta \`P91\`). Si no se facilita ni \`P91\` ni \`P01\`,
los indicadores que requieren población se devuelven como \`NA_real\_\`.

\*\*Corrientes (pares ordenados \`i -\> j\`, \`i != j\`).\*\* Usando
\`p_fin = P01\` (o \`P91\` si falta \`P01\`) se calculan: \`mE = 1000 \*
M\[i,j\] / (p_fin\[i\] - I\[i\] + E\[i\])\` (tasa de emigración parcial,
con denominador la población de 1991 reconstruida desde el censo final);
\`mI = 1000 \* M\[i,j\] / p_fin\[j\]\` (tasa de inmigración parcial);
\`TBI = 1000 \* (M\[i,j\] + M\[j,i\]) / (p_fin\[i\] + p_fin\[j\])\`
(tasa bruta de intercambio); \`TNI = 1000 \* (M\[i,j\] - M\[j,i\]) /
(p_fin\[i\] + p_fin\[j\])\` (tasa neta de intercambio) e \`IC =
(M\[i,j\] - M\[j,i\]) / (M\[i,j\] + M\[j,i\])\` (índice de
compensación).

## Examples

``` r
m <- matrix(c(900, 20, 30,
               15, 800, 40,
               25, 35, 700), nrow = 3, byrow = TRUE,
            dimnames = list(c("A", "B", "C"), c("A", "B", "C")))
r <- DemBas_indicadores_matriz_migracion(
  m, P91 = c(A = 1000, B = 900, C = 800),
  P01 = c(A = 940, B = 875, C = 785),
  Exterior = c(A = 10, B = 0, C = 5))
r$indicadores
#>   territorio  P91 P01 P_media  E  I  SM intercambio prop_emigracion
#> 1          A 1000 940   970.0 50 30 -20          80        5.000000
#> 2          B  900 875   887.5 55 75  20         130        6.111111
#> 3          C  800 785   792.5 60 80  20         140        7.500000
#>   prop_inmigracion        e         i        mb        mn efectividad
#> 1         3.191489 5.000000  3.000000  8.247423 -2.061856    25.00000
#> 2         8.571429 6.111111  8.333333 14.647887  2.253521    15.38462
#> 3        10.191083 7.500000 10.000000 17.665615  2.523659    14.28571
#>   indice_atraccion migracion_diferencial
#> 1        0.4378378            -0.1818182
#> 2        1.2162162             0.0000000
#> 3        1.4594595             0.2272727
head(r$corrientes)
#>   origen destino M_ij M_ji       mE       mI      TBI       TNI          IC
#> 1      B       A   15   20 17.54386 15.95745 19.28375 -2.754821 -0.14285714
#> 2      C       A   25   30 32.67974 26.59574 31.88406 -2.898551 -0.09090909
#> 3      A       B   20   15 20.83333 22.85714 19.28375  2.754821  0.14285714
#> 4      C       B   35   40 45.75163 40.00000 45.18072 -3.012048 -0.06666667
#> 5      A       C   30   25 31.25000 38.21656 31.88406  2.898551  0.09090909
#> 6      B       C   40   35 46.78363 50.95541 45.18072  3.012048  0.06666667
```
