# DemographyBasic 0.1.14 (2026-12-20)

## Correcciones

* `DemBas_dem_EdadMedia_t()` devolvía la edad media **dividida entre 1.000**
  (un `/1000` erróneo en el numerador). Ahora devuelve la media ponderada
  correcta, con independencia de la escala (por 1 o por 1.000) de las tasas.
  **Atención:** si tu código compensaba el error multiplicando por 1.000,
  quita esa corrección al actualizar.
* Se añade validación de longitudes en `DemBas_dem_TasaEspecifica_t()` y en
  `DemBas_dem_EdadMedia_t()` (antes R reciclaba vectores en silencio) y se
  rechaza el denominador cero en la edad media.
* Documentada en `DemBas_dem_ISinteticoCoyuntural_t()` la escala exigida
  (tasas por 1, no por 1.000): pasarle la salida de `TasaEspecifica_t()`
  sin dividir entre 1.000 multiplica el ISF por 1.000.

## Tests

* Se estrena la suite `tests/testthat/` con valores de referencia de los
  ejercicios de Vinuesa y Puga (tasas, ISF, edad media, generaciones,
  tabla de vida abreviada).

# DemographyBasic 0.1.13

* Última versión previa a esta reanudación del mantenimiento: cálculo de
  tablas de vida (completas y abreviadas), tasas brutas/generales/
  específicas, pirámides de población, lectura de ficheros `.px`
  (INE/IECA) y presentación de tablas.
