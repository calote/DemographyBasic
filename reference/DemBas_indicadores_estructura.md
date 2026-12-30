# Calcula indicadores estructurales de una poblacion

Calcula indicadores estructurales de una poblacion

## Usage

``` r
DemBas_indicadores_estructura(datos, grupos_edad = c(0, 15, 65, Inf))
```

## Arguments

- datos:

  Data frame con columnas: edad, sexo, poblacion

- grupos_edad:

  Vector con limites de grupos de edad (ej: c(0,15,65,Inf))

## Value

Data frame con indicadores

## Details

Calcula: - Ratio de dependencia (jovenes y ancianos) - Indice de
envejecimiento - Razon de masculinidad -
