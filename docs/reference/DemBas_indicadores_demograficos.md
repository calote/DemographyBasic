# Funcion "todo en uno": calcula indicadores demograficos completos

Funcion "todo en uno": calcula indicadores demograficos completos

## Usage

``` r
DemBas_indicadores_demograficos(datos, nacimientos = NA, l0 = 1e+05)
```

## Arguments

- datos:

  Data frame con columnas: edad, sexo, poblacion, defunciones (opcional)

- nacimientos:

  Numero anual de nacimientos

- l0:

  Raiz de la tabla de vida (defecto 100000)

## Value

Data frame resumen

## Details

Retorna un resumen con: - Tasas brutas (natalidad, mortalidad) -
Crecimiento natural - Indicadores estructurales - Esperanza de vida (si
hay defunciones)
