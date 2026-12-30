# Proyección de la población según modelos de crecimiento

Proyecta la población a \`tiempo\` años desde el origen (\`t = 0\`, con
población \`P0\`) mediante uno de los modelos clásicos:

- \`"aritmetico"\`:

  \`P(t) = P0 \* (1 + r \* t)\` (crecimiento lineal).

- \`"geometrico"\`:

  \`P(t) = P0 \* (1 + r)^t\` (crecimiento compuesto).

- \`"exponencial"\`:

  \`P(t) = P0 \* exp(r \* t)\` (crecimiento continuo).

- \`"logistico"\`:

  \`P(t) = K / (1 + exp(-r \* (t - t0)) \* (K / P0 - 1))\`, con \`K \>
  P0\`. Esta parametrización satisface \`P(t0) = P0\` (por tanto \`P(0)
  = P0\` con el \`t0 = 0\` por defecto), tiene asíntota superior \`K\`
  cuando \`t\` crece (si \`r \> 0\`) y asíntota inferior 0 hacia el
  pasado. El punto de inflexión se alcanza en \`t = t0 + log(K / P0 - 1)
  / r\`; en particular, con \`P0 = K / 2\` y \`t0 = 0\` se obtiene la
  forma habitual \`P(t) = K / (1 + exp(-r \* t))\`, cuyo punto de
  inflexión es \`t = 0\` (p. ej. \`P(1990) = K / 2\` si \`t\` se mide
  desde 1990). Un \`t0\` distinto de 0 desplaza horizontalmente la
  curva, de modo que la población igual a \`P0\` se alcanza en \`t =
  t0\` en lugar de \`t = 0\`.

Si \`tiempo\` es \`NULL\`, se proyecta sobre \`0:anos\` y se devuelve un
\`data.frame\` con columnas \`tiempo\` y \`poblacion\`. Si \`tiempo\` es
un escalar, se devuelve \*\*un único valor numérico\*\*; si es un vector
de longitud mayor que 1, se devuelve un \`data.frame\` con una fila por
tiempo. Con \`tiempo = 0\` (y \`t0 = 0\` en el modelo logístico) el
resultado es \`P0\`. Los argumentos \`K\` y \`t0\` solo se usan con
\`metodo = "logistico"\`.

## Usage

``` r
DemBas_proyecta_modelos(
  P0,
  r,
  anos = 5,
  metodo = c("aritmetico", "geometrico", "exponencial", "logistico"),
  K = NULL,
  t0 = 0,
  tiempo = NULL
)
```

## Arguments

- P0:

  Población en el origen \`t = 0\` (escalar numérico positivo).

- r:

  Tasa anual de crecimiento (escalar numérico finito).

- anos:

  Horizonte de proyección en años, usado solo cuando \`tiempo = NULL\`
  (\`tiempo = 0:anos\`). Debe ser entero no negativo.

- metodo:

  Modelo de crecimiento: \`"aritmetico"\` (defecto), \`"geometrico"\`,
  \`"exponencial"\` o \`"logistico"\`.

- K:

  Umbral máximo de población (capacidad de carga), obligatorio y
  estrictamente mayor que \`P0\` cuando \`metodo = "logistico"\`.

- t0:

  Tiempo en el que el modelo logístico alcanza \`P0\` (escalar numérico
  finito, por defecto \`0\`). Ver detalles.

- tiempo:

  Vector opcional de tiempos (años desde el origen) a los que se evalúa
  la proyección. Si es escalar, el valor devuelto es numérico; si es
  \`NULL\`, se usa \`seq.int(0, anos)\`.

## Value

Valor numérico si \`tiempo\` es escalar; en caso contrario,
\`data.frame\` con columnas \`tiempo\` y \`poblacion\`.

## Examples

``` r
# Ejercicio E8.1: proyección a 2009 desde 2004 (t = 5) con r = 0,00550008
r2003 <- 4134192 / 4111578 - 1
DemBas_proyecta_modelos(4134192, r2003, tiempo = 5, metodo = "aritmetico")
#> [1] 4247884
DemBas_proyecta_modelos(4134192, r2003, tiempo = 5, metodo = "geometrico")
#> [1] 4249141
DemBas_proyecta_modelos(4134192, r2003, tiempo = 5, metodo = "exponencial")
#> [1] 4249462
# Logístico: P(1990) = 4.000.000 = K/2, 19 años hasta 2009
DemBas_proyecta_modelos(4e6, r2003, metodo = "logistico", K = 8e6, tiempo = 19)
#> [1] 4208813
```
