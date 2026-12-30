# Tipologia de poblaciones segun las ramas de actividad

Calcula, para cada rama de actividad, la media y la desviacion estandar
muestral de los porcentajes entre territorios, asi como el umbral
\`media + DE\` que detecta concentracion alta. Clasifica cada territorio
como \`"especializada"\` cuando alguna de sus ramas supera su umbral.

## Usage

``` r
DemBas_tipologia_ramas(porcentajes, nombres = NULL, umbral = "media_de")
```

## Arguments

- porcentajes:

  Matriz o \`data.frame\` de porcentajes por rama (filas = territorios,
  columnas = ramas), o vector numerico de porcentajes de un unico
  territorio.

- nombres:

  Vector opcional de nombres: para una matriz/data.frame nombra las
  filas (territorios); para un vector nombra las ramas.

- umbral:

  Regla de umbral; actualmente solo \`"media_de"\` (\\media + DE\\ por
  rama).

## Value

\`data.frame\` con columnas \`Territorio\`, \`Rama\`, \`Porcentaje\`,
\`Media\`, \`DE\`, \`Umbral\`, \`Supera_umbral\`, \`rama_dominante\` y
\`clasificacion\` (\`"especializada"\` o \`"no_especializada"\`).

## Details

Acepta una matriz o \`data.frame\` con filas = territorios y columnas =
ramas, o un vector unico (un solo territorio con tantas ramas como
elementos; \`nombres\` nombra entonces las ramas). Si solo hay un
territorio la desviacion estandar muestral y el umbral son
\`NA_real\_\`, y la clasificacion tambien es \`NA_character\_\`.

El resultado esta en formato largo: una fila por combinacion territorio
x rama, con las estadisticas de la rama repetidas y la rama dominante y
clasificacion de cada territorio.

## Examples

``` r
p <- matrix(c(12.5, 11.6, 13.4, 62.5,
               0.8, 13.5,  9.6, 76.1), nrow = 2, byrow = TRUE,
             dimnames = list(c("Andalucia", "Madrid"),
                             c("Ag", "Ind", "Cons", "Serv")))
DemBas_tipologia_ramas(p)
#>   Territorio Rama Porcentaje Media       DE   Umbral Supera_umbral
#> 1  Andalucia   Ag       12.5  6.65 8.273149 14.92315         FALSE
#> 2     Madrid   Ag        0.8  6.65 8.273149 14.92315         FALSE
#> 3  Andalucia  Ind       11.6 12.55 1.343503 13.89350         FALSE
#> 4     Madrid  Ind       13.5 12.55 1.343503 13.89350         FALSE
#> 5  Andalucia Cons       13.4 11.50 2.687006 14.18701         FALSE
#> 6     Madrid Cons        9.6 11.50 2.687006 14.18701         FALSE
#> 7  Andalucia Serv       62.5 69.30 9.616652 78.91665         FALSE
#> 8     Madrid Serv       76.1 69.30 9.616652 78.91665         FALSE
#>   rama_dominante    clasificacion
#> 1           Serv no_especializada
#> 2           Serv no_especializada
#> 3           Serv no_especializada
#> 4           Serv no_especializada
#> 5           Serv no_especializada
#> 6           Serv no_especializada
#> 7           Serv no_especializada
#> 8           Serv no_especializada
DemBas_tipologia_ramas(c(12.5, 11.6, 13.4, 62.5),
                       nombres = c("Ag", "Ind", "Cons", "Serv"))
#>    Territorio Rama Porcentaje Media DE Umbral Supera_umbral rama_dominante
#> 1 Territorio1   Ag       12.5  12.5 NA     NA            NA           Serv
#> 2 Territorio1  Ind       11.6  11.6 NA     NA            NA           Serv
#> 3 Territorio1 Cons       13.4  13.4 NA     NA            NA           Serv
#> 4 Territorio1 Serv       62.5  62.5 NA     NA            NA           Serv
#>   clasificacion
#> 1          <NA>
#> 2          <NA>
#> 3          <NA>
#> 4          <NA>
```
