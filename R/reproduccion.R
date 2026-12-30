#
# REPRODUCCION (TASA BRUTA Y TASA NETA DE REPRODUCCION) ------
#

## Indicadores de reproduccion a partir de las tasas especificas de
## fecundidad por edad y sexo del nacido, la sex ratio al nacimiento y
## la supervivencia de las hijas hasta la edad de la madre.


#' Proporción de niñas entre los nacimientos (sex ratio al nacimiento)
#'
#' Calcula la proporción de nacimientos femeninos sobre el total de
#' nacimientos del período. Admite dos vías equivalentes: a partir de los
#' efectivos de nacimientos por grupo de edad de la madre
#' (`sum(vNacF_x_t) / sum(vNacTot_x_t)`), o a partir de las tasas
#' específicas de fecundidad femeninas y totales
#' (`sum(vTEFf_x_t) / sum(vTEF_x_t)`), pues el denominador común de
#' población femenina se cancela al tomar el cociente.
#'
#' @param vNacF_x_t Vector numérico con el número de nacimientos de niñas
#'   por grupo de edad de la madre en el período t. En la vía de tasas
#'   específicas no se necesita (puede omitirse o pasarse como `NULL`).
#' @param vNacTot_x_t Vector numérico opcional con el total de nacimientos
#'   (niñas y niños) por grupo de edad de la madre en el período t. Debe
#'   tener la misma longitud que `vNacF_x_t`. Si se proporciona, tiene
#'   prioridad sobre los argumentos de tasas.
#' @param vTEFf_x_t Vector numérico opcional con las tasas específicas de
#'   fecundidad de nacimientos femeninos por grupo de edad (en tantos por
#'   mil, o en cualquier unidad coherente con `vTEF_x_t`).
#' @param vTEF_x_t Vector numérico opcional con las tasas específicas de
#'   fecundidad totales por grupo de edad, en las mismas unidades que
#'   `vTEFf_x_t`.
#'
#' @return Valor numérico único con la proporción de niñas sobre el total
#'   de nacimientos (tanto por uno, habitualmente cercano a 0,485).
#'
#' @examples
#' # Vía de efectivos de nacimientos (España, 1999)
#' nac_f <- c(5338, 18909, 53405, 71612, 30117, 4368, 170)
#' nac_tot <- c(11198, 39084, 109707, 148163, 61726, 8878, 355)
#' DemBas_dem_SexRatioNacimiento_t(nac_f, nac_tot)
#'
#' # Vía de tasas específicas de fecundidad (mismo resultado)
#' pob_muj <- c(1338571.5, 1630170.5, 1635130.5, 1631330,
#'              1563653.5, 1415467, 1253564)
#' DemBas_dem_SexRatioNacimiento_t(
#'   vTEFf_x_t = 1000 * nac_f / pob_muj,
#'   vTEF_x_t = 1000 * nac_tot / pob_muj
#' )
#'
#' @export
DemBas_dem_SexRatioNacimiento_t <- function(vNacF_x_t, vNacTot_x_t = NULL,
                                            vTEFf_x_t = NULL,
                                            vTEF_x_t = NULL) {
  if (!is.null(vNacTot_x_t)) {
    if (missing(vNacF_x_t) || is.null(vNacF_x_t)) {
      stop("vNacF_x_t es obligatorio cuando se proporciona vNacTot_x_t")
    }
    if (!is.numeric(vNacF_x_t) || !is.numeric(vNacTot_x_t)) {
      stop("vNacF_x_t y vNacTot_x_t deben ser vectores numericos")
    }
    if (length(vNacF_x_t) != length(vNacTot_x_t)) {
      stop("vNacF_x_t y vNacTot_x_t deben tener la misma longitud")
    }
    numerador <- sum(vNacF_x_t, na.rm = TRUE)
    denominador <- sum(vNacTot_x_t, na.rm = TRUE)
  } else if (!is.null(vTEFf_x_t) || !is.null(vTEF_x_t)) {
    if (is.null(vTEFf_x_t) || is.null(vTEF_x_t)) {
      stop("Para la via de tasas deben proporcionarse vTEFf_x_t y vTEF_x_t")
    }
    if (!is.numeric(vTEFf_x_t) || !is.numeric(vTEF_x_t)) {
      stop("vTEFf_x_t y vTEF_x_t deben ser vectores numericos")
    }
    if (length(vTEFf_x_t) != length(vTEF_x_t)) {
      stop("vTEFf_x_t y vTEF_x_t deben tener la misma longitud")
    }
    numerador <- sum(vTEFf_x_t, na.rm = TRUE)
    denominador <- sum(vTEF_x_t, na.rm = TRUE)
  } else {
    stop("Debe proporcionarse vNacTot_x_t o el par vTEFf_x_t y vTEF_x_t")
  }

  if (!is.finite(denominador) || denominador <= 0) {
    stop("El denominador (suma de nacimientos o de tasas totales) debe ser > 0")
  }

  numerador / denominador
}


#' Tasa bruta de reproducción (o de reemplazamiento)
#'
#' Número medio de hijas por mujer que llegarían a tener las mujeres de una
#' cohorte hipotética sometida a las tasas específicas de fecundidad femenina
#' del período, sin tener en cuenta la mortalidad de las madres. Se calcula
#' por dos vías equivalentes:
#' \describe{
#'   \item{A partir del ISF y la sex ratio al nacimiento:}{
#'     `ISF * sex_ratio`, donde `ISF` es el índice sintético de fecundidad
#'     (tanto por uno) y `sex_ratio` la proporción de niñas sobre nacimientos.}
#'   \item{A partir de las tasas específicas femeninas (por 1000):}{
#'     `amplitud_intEdad * sum(vTEFf_x_t, na.rm = TRUE) / 1000`.}
#' }
#'
#' @param vTEFf_x_t Vector numérico con las tasas específicas de fecundidad
#'   correspondientes a nacimientos femeninos, expresadas por cada 1000
#'   mujeres de cada grupo de edad. No se requiere si se proporcionan
#'   `ISF` y `sex_ratio`.
#' @param amplitud_intEdad Valor numérico positivo con la amplitud (en años)
#'   de los grupos de edad: 1 para edades simples, 5 para grupos
#'   quinquenales. Por defecto 1.
#' @param ISF Valor numérico opcional con el índice sintético de fecundidad
#'   (tanto por uno). Debe acompañarse de `sex_ratio`.
#' @param sex_ratio Valor numérico opcional con la proporción de niñas sobre
#'   el total de nacimientos (tanto por uno). Debe acompañarse de `ISF`.
#'
#' @return Valor numérico único con la tasa bruta de reproducción, en hijas
#'   por mujer (valores próximos a 1 indican reemplazamiento).
#'
#' @examples
#' # Australia, 1996 (grupos quinquenales)
#' n_ninas <- c(5988, 21807, 40278, 37227, 15359, 2470, 61)
#' mujeres <- c(621542, 694273, 709746, 720453, 727555, 672182, 640985)
#' tef_f <- 1000 * n_ninas / mujeres
#'
#' # Via de tasas especificas femeninas
#' DemBas_dem_TasaBrutaReproduccion_t(tef_f, amplitud_intEdad = 5)
#'
#' # Via de ISF y sex ratio al nacimiento
#' DemBas_dem_TasaBrutaReproduccion_t(
#'   ISF = 1.795192,
#'   sex_ratio = 123190 / 253668
#' )
#'
#' @export
DemBas_dem_TasaBrutaReproduccion_t <- function(vTEFf_x_t,
                                               amplitud_intEdad = 1,
                                               ISF = NULL,
                                               sex_ratio = NULL) {
  if (!is.null(ISF) || !is.null(sex_ratio)) {
    if (is.null(ISF) || is.null(sex_ratio)) {
      stop("ISF y sex_ratio deben proporcionarse ambos para esta via")
    }
    if (!is.numeric(ISF) || length(ISF) != 1L || !is.finite(ISF)) {
      stop("ISF debe ser un unico valor numerico finito")
    }
    if (!is.numeric(sex_ratio) || length(sex_ratio) != 1L ||
        !is.finite(sex_ratio)) {
      stop("sex_ratio debe ser un unico valor numerico finito")
    }
    return(ISF * sex_ratio)
  }

  if (missing(vTEFf_x_t) || is.null(vTEFf_x_t)) {
    stop("Debe proporcionarse vTEFf_x_t o el par ISF y sex_ratio")
  }
  if (!is.numeric(vTEFf_x_t)) {
    stop("vTEFf_x_t debe ser un vector numerico")
  }
  if (!is.numeric(amplitud_intEdad) || length(amplitud_intEdad) != 1L ||
      !is.finite(amplitud_intEdad) || amplitud_intEdad <= 0) {
    stop("amplitud_intEdad debe ser un unico valor numerico positivo")
  }

  amplitud_intEdad * sum(vTEFf_x_t, na.rm = TRUE) / 1000
}


#' Tasa neta de reproducción
#'
#' Número medio de hijas por mujer que sobreviven hasta la edad de la madre
#' (longitud de la generación), incorporando la mortalidad femenina entre el
#' nacimiento y las edades reproductivas. Admite dos vías:
#' \describe{
#'   \item{Con probabilidades de supervivencia (tanto por uno):}{
#'     `amplitud_intEdad * sum((vTEFf_x_t / 1000) * vProbSupervivencia_x,
#'     na.rm = TRUE)`, donde `vProbSupervivencia_x = 5Lx / (5 * l0)`.}
#'   \item{Con la población estacionaria de la tabla de mortalidad:}{
#'     `sum(vTEFf_x_t * v5Lx, na.rm = TRUE) / (1000 * l0)`, donde `v5Lx` son
#'     las personas-año vividas en cada grupo de edad sobre una base de
#'     `l0` nacimientos anuales (habitualmente 100000).}
#' }
#'
#' @param vTEFf_x_t Vector numérico con las tasas específicas de fecundidad
#'   correspondientes a nacimientos femeninos, expresadas por cada 1000
#'   mujeres de cada grupo de edad.
#' @param vProbSupervivencia_x Vector numérico opcional con la probabilidad
#'   de que una hija sobreviva hasta la edad de la madre en cada grupo de
#'   edad (tanto por uno, entre 0 y 1). Debe tener la misma longitud que
#'   `vTEFf_x_t`. No puede suministrarse junto con `v5Lx`.
#' @param v5Lx Vector numérico opcional con la población estacionaria
#'   (`nLx`) por grupo de edad de la tabla de mortalidad femenina, sobre
#'   una base de `l0` nacimientos. Debe tener la misma longitud que
#'   `vTEFf_x_t`. No puede suministrarse junto con `vProbSupervivencia_x`.
#' @param l0 Valor numérico positivo con la base de nacimientos de la tabla
#'   de mortalidad de la que procede `v5Lx`. Por defecto 100000.
#' @param amplitud_intEdad Valor numérico positivo con la amplitud (en años)
#'   de los grupos de edad: 1 para edades simples, 5 para grupos
#'   quinquenales. Por defecto 1.
#'
#' @return Valor numérico único con la tasa neta de reproducción, en hijas
#'   por mujer (valores inferiores a 1 indican fecundidad por debajo del
#'   reemplazamiento).
#'
#' @examples
#' # Australia, 1996 (probabilidades de supervivencia, tanto por uno)
#' n_ninas <- c(5988, 21807, 40278, 37227, 15359, 2470, 61)
#' mujeres <- c(621542, 694273, 709746, 720453, 727555, 672182, 640985)
#' sup <- c(0.99175, 0.98985, 0.98792, 0.98566, 0.98261, 0.97826, 0.97152)
#' tef_f <- 1000 * n_ninas / mujeres
#' DemBas_dem_TasaNetaReproduccion_t(tef_f, vProbSupervivencia_x = sup,
#'                                   amplitud_intEdad = 5)
#'
#' # España, 1999 (poblacion estacionaria 5Lx sobre l0 = 100000)
#' v5Lx <- c(496356, 495681, 494931, 493899, 492431, 490273, 487092)
#' DemBas_dem_TasaNetaReproduccion_t(tef_f, v5Lx = v5Lx, l0 = 100000)
#'
#' @export
DemBas_dem_TasaNetaReproduccion_t <- function(vTEFf_x_t,
                                              vProbSupervivencia_x = NULL,
                                              v5Lx = NULL,
                                              l0 = 100000,
                                              amplitud_intEdad = 1) {
  if (missing(vTEFf_x_t) || is.null(vTEFf_x_t)) {
    stop("vTEFf_x_t es obligatorio")
  }
  if (!is.numeric(vTEFf_x_t)) {
    stop("vTEFf_x_t debe ser un vector numerico")
  }
  if (!is.numeric(l0) || length(l0) != 1L || !is.finite(l0) || l0 <= 0) {
    stop("l0 debe ser un unico valor numerico positivo")
  }
  if (!is.numeric(amplitud_intEdad) || length(amplitud_intEdad) != 1L ||
      !is.finite(amplitud_intEdad) || amplitud_intEdad <= 0) {
    stop("amplitud_intEdad debe ser un unico valor numerico positivo")
  }

  con_prob <- !is.null(vProbSupervivencia_x)
  con_Lx <- !is.null(v5Lx)
  if (con_prob && con_Lx) {
    stop("Debe proporcionarse exactamente uno de vProbSupervivencia_x o v5Lx")
  }
  if (!con_prob && !con_Lx) {
    stop("Debe proporcionarse exactamente uno de vProbSupervivencia_x o v5Lx")
  }

  vector_sup <- if (con_prob) vProbSupervivencia_x else v5Lx
  nombre_sup <- if (con_prob) "vProbSupervivencia_x" else "v5Lx"
  if (!is.numeric(vector_sup)) {
    stop(nombre_sup, " debe ser un vector numerico")
  }
  if (length(vTEFf_x_t) != length(vector_sup)) {
    stop("vTEFf_x_t y ", nombre_sup, " deben tener la misma longitud")
  }

  if (con_prob) {
    amplitud_intEdad *
      sum((vTEFf_x_t / 1000) * vProbSupervivencia_x, na.rm = TRUE)
  } else {
    sum(vTEFf_x_t * v5Lx, na.rm = TRUE) / (1000 * l0)
  }
}
