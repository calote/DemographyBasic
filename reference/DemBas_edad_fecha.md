# Edad censal, edad padronal y edad exacta a partir de la cohorte y la fecha

Calcula la edad segun las dos reglas clasicas de registro (E7.1 de los
apuntes) y la edad exacta en la fecha de referencia:

- \`"censal"\`: edad cumplida \*\*durante el ano natural\*\*,
  \`edad_cumplida = anio - cohorte\`, independientemente de que el
  aniversario caiga antes o despues de la fecha censal.

- \`"padron"\`: anos \*\*cumplidos en la fecha de referencia\*\* (1 de
  enero por defecto), \`edad_cumplida = anio - cohorte -
  as.integer(aniversario \> fecha)\`.

- \`edad_exacta\`: anos cumplidos en \`fecha\` mas la fraccion de ano
  transcurrida desde el ultimo cumpleanos, \`anos_cumplidos_en_fecha +
  dias_desde_ultimo_cumpleanos / 365.2425\`.

Para los nacidos el 4-4-1972 (E7.1): en el Censo de 2001 (1-11-2001)
\`edad_cumplida = 29\` y \`edad_exacta = 29 + 211/365.2425 = 29,5777\`
anos; en el Padron de 2002 (1-1-2002) \`edad_cumplida = 29\` y
\`edad_exacta = 29 + 272/365.2425 = 29,7447\` anos.

## Usage

``` r
DemBas_edad_fecha(
  cohorte,
  anio,
  mes = 1,
  dia = 1,
  tipo = c("censal", "padron"),
  fecha = NULL,
  formato = c("data.frame", "lista")
)
```

## Arguments

- cohorte:

  Ano de nacimiento (numerico, escalar o vector).

- anio:

  Ano de referencia del censo o del padron (numerico).

- mes:

  Mes de nacimiento (1 a 12, por defecto 1).

- dia:

  Dia de nacimiento (1 a 31, por defecto 1).

- tipo:

  \`"censal"\` (por defecto) o \`"padron"\`; se admite coincidencia
  parcial.

- fecha:

  Fecha de referencia (\`Date\` o cadena \`"AAAA-MM-DD"\`). Por defecto
  es el 1 de enero de \`anio\` (fecha padronal); para conocer la edad
  exacta en la fecha censal se debe pasar explicitamente (p. ej.
  \`as.Date("2001-11-01")\`).

- formato:

  \`"data.frame"\` (por defecto) o \`"lista"\`.

## Value

Data.frame (o lista si \`formato = "lista"\`) con \`edad_cumplida\`,
\`edad_exacta\`, \`aniversario\` y las columnas de contexto \`cohorte\`,
\`anio\`, \`fecha\` y \`tipo\`, una fila por observacion.

## Examples

``` r
## E7.1: nacidos el 4-4-1972
DemBas_edad_fecha(1972, 2001, 4, 4, tipo = "censal",
                  fecha = as.Date("2001-11-01"))
#>   cohorte anio      fecha aniversario edad_cumplida edad_exacta   tipo
#> 1    1972 2001 2001-11-01  2001-04-04            29     29.5777 censal
DemBas_edad_fecha(1972, 2002, 4, 4, tipo = "padron")
#>   cohorte anio      fecha aniversario edad_cumplida edad_exacta   tipo
#> 1    1972 2002 2002-01-01  2002-04-04            29    29.74471 padron
```
