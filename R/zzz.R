#' @importFrom dplyr "%>%" arrange case_when filter group_by lag mutate pull select ungroup
#' @importFrom ggplot2 aes coord_flip element_blank element_line element_text
#'   facet_wrap geom_bar geom_col geom_hline geom_label geom_line geom_point
#'   geom_rect geom_segment geom_step geom_text ggplot guides labs
#'   position_stack scale_color_manual scale_fill_manual scale_x_continuous
#'   scale_y_continuous theme theme_light theme_minimal
#' @importFrom forcats fct_drop
#' @importFrom kableExtra kable_styling landscape row_spec
#' @importFrom knitr kable
#' @importFrom legendry guide_axis_base
#' @importFrom stringr fixed
#' @importFrom stringr str_length str_locate_all str_split str_sub
#' @importFrom tibble tibble
#' @importFrom utils download.file globalVariables read.table tail
NULL

.onLoad <- function(libname, pkgname) {
  suppressPackageStartupMessages({
    requireNamespace("kableExtra", quietly = TRUE)
    requireNamespace("legendry", quietly = TRUE)
    requireNamespace("dplyr", quietly = TRUE)
    requireNamespace("ggplot2", quietly = TRUE)
    requireNamespace("tibble", quietly = TRUE)
    requireNamespace("stringr", quietly = TRUE)
    requireNamespace("forcats", quietly = TRUE)
  })
}

.onAttach <- function(libname, pkgname) {
  packageStartupMessage("\u2713 DemographyBasic listo")
}

# Variables de datos utilizadas en evaluacion no estandar (dplyr/ggplot2):
# se registran para que R CMD check no las confunda con variables ausentes.
utils::globalVariables(c(
  "Caso", "Edad", "GGEdad", "Lx", "Pob", "Poblacion", "Poblacion2", "Pop",
  "Porcentajes", "PorcentajesGGEdad", "PorcentajesSexo", "Sexo", "Total", "Tx",
  "amplitud", "densidad", "densidad_ajustada", "dx", "edad_grupo", "ex",
  "hombre", "lx", "mujer", "nLx", "ndx", "npx", "nqx", "poblacion",
  "poblacion_ajustada", "poblacion_total", "porcentaje", "porcentaje_grafico",
  "px", "qx", "sexo", "tipo", "total",
  # variables de las funciones nuevas (lexis, ternario, migracion):
  "x", "y", "xend", "yend", "lab", "grupo", "punto",
  "color", "flujo", "destino", "origen", "edad",
  # nuevas funciones de piramides/lexis (transmute y group_by):
  ".data", "GEdad5", "GEdad5Num"
))
