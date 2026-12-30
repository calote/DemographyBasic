# Estructura de datos esperada para funciones de pirámides

El data.frame o tibble de entrada debe contener las siguientes columnas:

- Edad:

  Variable categórica (character o factor) con las edades (simples o
  grupos de edad)

- Sexo:

  Variable categórica (character o factor) con los valores "Hombre" y
  "Mujer" (o etiquetas equivalentes)

- Poblacion:

  Variable numérica con los valores de población (absolutos)

- Caso:

  (Opcional) Variable categórica para pirámides compuestas por
  categorías

Crea pirámides poblacionales usando ggplot2

## Usage

``` r
DemBas_piramide_ggplot2(
  datosPiramide,
  porcentajes = TRUE,
  etiquetas = FALSE,
  etiquetas.size = 4,
  UsaCaso = FALSE,
  etiq.hombre = "Hombre",
  etiq.mujer = "Mujer",
  colorear = "Sexo",
  colores = NULL,
  porc.X.ini = 0,
  porc.X.by = 0.5
)
```

## Arguments

- datosPiramide:

  data.frame o tibble con columnas:

  Edad

  :   Variable categórica con edades (simples o grupos)

  Sexo

  :   Variable categórica ("Hombre" o "Mujer")

  Poblacion

  :   Variable numérica (absolutos)

  Caso

  :   (Opcional) Variable categórica para pirámides compuestas

- porcentajes:

  Valor lógico. Si TRUE, muestra la población en porcentajes respecto al
  total. Por defecto TRUE.

- etiquetas:

  Valor lógico. Si TRUE, muestra etiquetas con los valores en las
  barras. Por defecto FALSE.

- etiquetas.size:

  Valor numérico que controla el tamaño del texto de las etiquetas. Por
  defecto 4.

- UsaCaso:

  Valor lógico. Si TRUE, calcula porcentajes por cada categoría de la
  variable "Caso". Por defecto FALSE.

- etiq.hombre:

  Cadena de texto con la etiqueta para hombres. Por defecto "Hombre".

- etiq.mujer:

  Cadena de texto con la etiqueta para mujeres. Por defecto "Mujer".

- colorear:

  Cadena de texto que indica la variable para el color de las barras:
  "Sexo", "Edad" o "Poblacion". Por defecto "Sexo".

- colores:

  Vector opcional de colores para las barras.

- porc.X.ini:

  Valor numérico para el límite inferior inicial del eje Y cuando se
  usan porcentajes. Por defecto 0.

- porc.X.by:

  Valor numérico para el intervalo de los ticks del eje Y cuando se usan
  porcentajes. Por defecto 0.5 (p. ej. 1 para mostrar solo los
  porcentajes enteros).

## Value

Objeto ggplot2 con la pirámide poblacional.

## Details

Genera una pirámide de población con barras enfrentadas para hombres y
mujeres. Admite opciones de personalización para colores, etiquetas,
porcentajes y esquema de color por edad, sexo o población.

## Examples

``` r
if (FALSE) { # \dontrun{
dfej02a <- DemBas_read_px(system.file("examples/9663.px",
                                      package = "DemographyBasic"))
head(dfej02a)
tp1 <- dfej02a %>%
  dplyr::filter(Periodo == "1 de enero de  2017",
                Edad.simple == "Total") %>%
  dplyr::select("Sexo", "value")

dfPir2017 <- dfej02a %>%
  dplyr::filter(Periodo == "1 de enero de  2017",
                !Sexo == "Ambos sexos",
                !Edad.simple %in% c("100 y más años", "Total")) %>%
  dplyr::select(Edadchar = Edad.simple, Sexo, Poblacion = value)
dfPir2017$Edad <- DemBas_extrae_codigo_provincia(dfPir2017$Edadchar)
dfPir2017$Edad <- factor(dfPir2017$Edad, levels = unique(dfPir2017$Edad))
dfPir2017$Poblacion[is.na(dfPir2017$Poblacion)] <- 0

DemBas_piramide_ggplot2(dfPir2017,
                        etiq.hombre = "Hombres",
                        etiq.mujer = "Mujeres") +
  labs(title = "Pirámide de Población de España en 2017") +
  scale_x_discrete(breaks = seq(0, 105, by = 5),
                  labels = paste0(as.character(seq(0, 105, by = 5)), ""))
} # }
```
