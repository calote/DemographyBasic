# Calcula la edad media de un evento a partir de etiquetas de edad

Construye las marcas de clase de cada grupo a partir de etiquetas de
edad numéricas y delega el cálculo de la media ponderada en
\[DemBas_dem_EdadMedia_t()\]. Por ejemplo, con \`punto_medio = 0.5\` la
etiqueta \`"15-19"\` da la marca 17,5 y la etiqueta \`"15"\` da 15,5.
Los extremos abiertos (\`"\<15"\`, \`"60+"\`, \`"\>=60"\`, \`"100+"\`,
\`"85 y más"\`, etc.) se excluyen por defecto al no tener una marca de
edad fiable.

## Usage

``` r
DemBas_dem_EdadMedia_abiertos_t(
  vEventos_x_t,
  etiquetas_x,
  punto_medio = 0.5,
  excluir_abiertos = TRUE
)
```

## Arguments

- vEventos_x_t:

  Vector numérico con el número de eventos (matrimonios, matrimonios de
  solteros, etc.) en cada grupo de edad.

- etiquetas_x:

  Vector de etiquetas de edad de la misma longitud que \`vEventos_x_t\`:
  textos como \`"15-19"\`, \`"15"\` o \`"\<15"\`, o bien edades
  numéricas simples.

- punto_medio:

  Número finito que se suma a la marca de clase (por defecto 0,5,
  suponiendo distribución lineal dentro del año de edad).

- excluir_abiertos:

  Lógico de longitud uno. Si es \`TRUE\` (por defecto), se omiten los
  grupos con etiqueta abierta; si es \`FALSE\` y aparece algún extremo
  abierto, se produce un error al no poder asignarle marca.

## Value

Un número con la edad media del evento en años.

## Examples

``` r
DemBas_dem_EdadMedia_abiertos_t(c(22, 108, 229, 40),
                               c("15", "16", "17", "60+"))
#> [1] 17.0766
DemBas_dem_EdadMedia_abiertos_t(c(2369, 11423, 7682),
                               c("15-19", "20-24", "25-29"))
#> [1] 23.73708
```
