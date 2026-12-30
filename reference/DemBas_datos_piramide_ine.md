# Descarga la ECP del INE y prepara datos de pirámide quinquenal

Equivalente a descargar la tabla con \[DemBas_import_px_INE()\] y llamar
a \[DemBas_datos_piramide_px()\]: por defecto usa la tabla 59238 (CCAA);
para provincias, \`id = "56945"\`.

## Usage

``` r
DemBas_datos_piramide_ine(ambito, anos, id = "59238", ficheropx = NULL)
```

## Arguments

- ambito:

  Nombre, código o etiqueta del ámbito.

- anos:

  Uno o varios años (a 1 de enero) a incluir.

- id:

  Identificador de la tabla INE. Por defecto \`"59238"\`.

- ficheropx:

  Ruta donde guardar el \`.px\` descargado; si es \`NULL\` se usa un
  fichero temporal.

## Value

tibble con \`Edad\`, \`Sexo\`, \`Poblacion\` y \`Caso\` (ver
\[DemBas_datos_piramide_px()\]).

## Examples

``` r
if (FALSE) { # \dontrun{
datos <- DemBas_datos_piramide_ine("Andalucía", c(2014, 2024),
                                    ficheropx = "datos/ine_59238.px")
DemBas_piramides_enfrentadas_ggplot2(datos, porcentajes = TRUE,
                                     UsaCaso = TRUE)
} # }
```
