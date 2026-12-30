#
# ESTANDARIZACION DIRECTA E INDIRECTA ------
#

## Tasas estandarizadas para comparar fenómenos (mortalidad, fecundidad,
## nupcialidad...) entre poblaciones con estructuras de edad distintas.
## Sin estandarizar se comparan estructuras, no riesgos.


#' Estandarización directa e indirecta de tasas
#'
#' Calcula tasas comparables entre dos poblaciones eliminando el efecto
#' de sus estructuras de edad:
#' \describe{
#'   \item{Directa (población tipo):}{se aplican las tasas específicas de
#'     la población de estudio a la estructura tipo:
#'     defunciones esperadas = suma_i r_i(estudio) * P_i(tipo) y
#'     tasa estandarizada = defunciones esperadas / P(tipo).}
#'   \item{Indirecta (tasas tipo, SMR):}{se aplican las tasas tipo a la
#'     población de estudio:
#'     defunciones esperadas = suma_i r_i(tipo) * P_i(estudio) y
#'     SMR = defunciones observadas / defunciones esperadas. La tasa
#'     estandarizada indirecta es SMR x tasa bruta tipo.}
#' }
#'
#' @param datos Data.frame con una fila por grupo de edad y columnas:
#'   \describe{
#'     \item{edad}{Grupo de edad (puede ser texto).}
#'     \item{pob_tipo}{Población tipo por edad.}
#'     \item{tasa_tipo}{Tasa específica de la población tipo (tanto por
#'       uno).}
#'     \item{pob_estudio}{Población de estudio por edad.}
#'     \item{tasa_estudio}{(Método directo) Tasa específica de la
#'       población de estudio (tanto por uno).}
#'     \item{def_estudio}{(Método indirecto) Defunciones observadas en la
#'       población de estudio. Si falta, se calcula como
#'       `tasa_estudio * pob_estudio`.}
#'   }
#' @param metodo `"directa"` o `"indirecta"`.
#' @param por_mil Lógico: expresar las tasas del resultado en tantos por
#'   mil (1000) en vez de tanto por uno.
#' @param tbm_tipo Opcional: tasa bruta conocida de la población tipo, en
#'   tanto por uno (o multiplicada por `1000` si `por_mil = TRUE`). En el
#'   método indirecto permite imponer una TBM publicada (p. ej. 9,5 ‰ para
#'   EEUU 1960) en lugar de calcularla a partir de `tasa_tipo`.
#' @param def_obs_total Opcional: total de defunciones observadas en la
#'   población de estudio, cuando no se dispone de `def_estudio` por grupo
#'   de edad (método indirecto).
#'
#' @return Lista con `tabla` (data.frame por edad con defunciones
#'   esperadas), `tasa_estandarizada`, `tasa_bruta_tipo`,
#'   `tasa_bruta_estudio`, `indice_comparativo` (100 = la de referencia)
#'   y, en indirecta, `smr` y `defunciones_esperadas`.
#'
#' @examples
#' ## Ejemplo mínimo con tres grupos de edad
#' d <- data.frame(
#'   edad = c("0-39", "40-64", "65 y mas"),
#'   pob_tipo = c(50000, 30000, 20000),
#'   tasa_tipo = c(0.001, 0.005, 0.040),
#'   pob_estudio = c(30000, 30000, 40000),
#'   tasa_estudio = c(0.0012, 0.006, 0.045))
#' DemBas_estandarizacion(d, metodo = "directa", por_mil = TRUE)
#' DemBas_estandarizacion(d, metodo = "indirecta", por_mil = TRUE)
#'
#' @export
DemBas_estandarizacion <- function(datos, metodo = c("directa", "indirecta"),
                                   por_mil = FALSE, tbm_tipo = NULL,
                                   def_obs_total = NULL) {
  metodo <- match.arg(metodo)
  nec <- c("edad", "pob_tipo", "pob_estudio")
  if (metodo == "indirecta") nec <- c(nec, "tasa_tipo")
  if (!all(nec %in% names(datos)))
    stop("`datos` debe tener columnas: ", paste(nec, collapse = ", "))
  if (is.null(datos$tasa_estudio) && is.null(datos$def_estudio)) {
    if (is.null(def_obs_total))
      stop("Falta tasa_estudio, def_estudio o def_obs_total en datos")
    datos$def_estudio <- 0
    datos$tasa_estudio <- 0
  }
  if (is.null(datos$tasa_estudio))
    datos$tasa_estudio <- datos$def_estudio / datos$pob_estudio
  if (is.null(datos$def_estudio))
    datos$def_estudio <- datos$tasa_estudio * datos$pob_estudio
  mult <- if (por_mil) 1000 else 1

  tasa_bruta_tipo <- if ("tasa_tipo" %in% names(datos))
    sum(datos$tasa_tipo * datos$pob_tipo) / sum(datos$pob_tipo) else NA_real_
  tbm_impuesta <- if (is.null(tbm_tipo)) NA_real_ else tbm_tipo / mult
  if (!is.null(tbm_tipo) && is.na(tbm_impuesta))
    stop("`tbm_tipo` debe ser un valor numerico")
  tasa_bruta_estudio <- sum(datos$def_estudio) / sum(datos$pob_estudio)

  if (metodo == "directa") {
    tabla <- datos
    tabla$def_esperadas <- tabla$tasa_estudio * tabla$pob_tipo
    def_esp <- sum(tabla$def_esperadas)
    tasa_est <- def_esp / sum(tabla$pob_tipo)
    smr <- NA_real_
    tasa_ref <- tasa_bruta_tipo
  } else {
    tabla <- datos
    tabla$def_esperadas <- tabla$tasa_tipo * tabla$pob_estudio
    def_esp <- sum(tabla$def_esperadas)
    def_obs <- if (is.null(def_obs_total)) sum(tabla$def_estudio) else def_obs_total
    smr <- def_obs / def_esp
    tasa_ref <- if (is.na(tbm_impuesta)) tasa_bruta_tipo else tbm_impuesta
    tasa_est <- smr * tasa_ref
    tabla$def_observadas <- if (is.null(def_obs_total)) tabla$def_estudio else NA_real_
  }
  list(
    metodo = metodo,
    tabla = tabla,
    defunciones_esperadas = def_esp,
    tasa_estandarizada = tasa_est * mult,
    tasa_bruta_tipo = tasa_ref * mult,
    tasa_bruta_tipo_calculada = tasa_bruta_tipo * mult,
    tasa_bruta_estudio = tasa_bruta_estudio * mult,
    indice_comparativo = if (is.finite(tasa_bruta_tipo))
      100 * tasa_est / tasa_bruta_tipo else NA_real_,
    smr = smr)
}
