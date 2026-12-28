# Diagrama de Lexis esquematico (periodo, edad y cohorte)

Dibuja el esquema vacio de un diagrama de Lexis: la franja vertical de
un periodo sombreada, las horizontales de edad, las diagonales de
cohorte a 45 grados y una cohorte resaltada en rojo. Sirve para situar
stocks (puntos y lineas), flujos (areas) y diagonales de generacion
antes de construir cualquier tasa. Es la version ligera (solo ggplot2)
frente a \[DemBas_lexis_valores()\], que dibuja valores en los
triangulos con LexisPlotR.

## Usage

``` r
DemBas_lexis_ggplot2(
  ano = 2024,
  cohorte = 1960,
  aniosEje = c(ano - 30, ano + 10),
  edades = c(0, 100),
  titulo = NULL
)
```

## Arguments

- ano:

  Anno central: la vertical sombreada es el periodo \`\[ano, ano + 1)\`.

- cohorte:

  Anno de nacimiento de la cohorte resaltada.

- aniosEje:

  Vector \`c(min, max)\` del eje de periodo.

- edades:

  Vector \`c(min, max)\` del eje de edad.

- titulo:

  Titulo del grafico. Por defecto se construye como \`"Diagrama de Lexis
  · cohorte \<cohorte\>"\`.

## Value

Un objeto ggplot (imprimible o guardable con \`ggsave()\`).

## Examples

``` r
DemBas_lexis_ggplot2()

DemBas_lexis_ggplot2(ano = 2011, cohorte = 1950)
```
