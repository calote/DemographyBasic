# Descomposicion Arriaga de la diferencia en esperanza de vida

Descomposicion Arriaga de la diferencia en esperanza de vida

## Usage

``` r
DemBas_decomposicion_arriaga(tv1, tv2, grupos_edad = c(0, 1, 5, 15, 45, 65))
```

## Arguments

- tv1:

  Tabla de vida poblacion 1

- tv2:

  Tabla de vida poblacion 2

- grupos_edad:

  Vector con limites de grupos de edad

## Value

Data frame con descomposicion

## Details

Descompone la diferencia en esperanza de vida en contribuciones por
grupo de edad. Metodo Arriaga: separa efecto de mortalidad temprana y
tardia.
