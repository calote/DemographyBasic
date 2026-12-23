#
# DIAGRAMA TERNARIO DE ESTRUCTURAS DE EDADES ------
#

## Diagrama triangular (ternario) de las estructuras por grandes grupos de
## edad (0-14, 15-64, 65 y más), el gráfico habitual del capítulo de
## estructuras de Susino (2016, figs. 10.9-10.11) y del de estructuras en
## Vinuesa (ed., 1997).
##
## Sin paquete ternario: las coordenadas baricéntricas se transforman a
## cartesianas a mano (vértices: jóvenes arriba, adultos abajo a la
## derecha, mayores abajo a la izquierda).


#' Diagrama ternario de estructuras por grandes grupos de edad
#'
#' Representa composiciones de tres partes que suman 100 (jóvenes,
#' adultos y mayores) en un triángulo equilátero: cada vértice es el
#' 100 % de un grupo y cada punto interior es una estructura. Permite
#' comparar territorios (un punto por territorio) y su evolución
#' (trayectoria uniendo los puntos por año), como en las figuras 10.9 y
#' 10.10 de Susino (2016).
#'
#' Detalles de lectura:
#' \itemize{
#'   \item Arriba: 100 % de jóvenes (0-14). Abajo a la derecha: 100 % de
#'     adultos (15-64). Abajo a la izquierda: 100 % de mayores (65+).
#'   \item Las líneas de rejilla son paralelas a los lados, cada 20 %.
#'   \item Con `trayectoria = TRUE` los puntos de cada `grupo` se unen en
#'     orden de `anio`, mostrando la evolución de la estructura.
#' }
#'
#' @param datos Data.frame con columnas:
#'   \describe{
#'     \item{grupo}{Territorio o serie (p. ej. "España", "Andalucía").}
#'     \item{anio}{(Opcional) Año de cada punto; necesario para las
#'       trayectorias.}
#'     \item{p_joven, p_adulta, p_mayor}{Proporciones de cada grupo.
#'       Pueden venir en tanto por uno (suman 1) o en tanto por ciento
#'       (suman 100): se normalizan automáticamente.}
#'   }
#' @param trayectoria Lógico: unir los puntos de cada grupo en orden de
#'   `anio`.
#' @param etiquetas Lógico: rotular cada punto con su `grupo` (y el año,
#'   si hay columna `anio` y no hay trayectorias con varios años).
#' @param fuente Texto de fuente al pie.
#' @param pie Texto del pie de figura.
#'
#' @return Un objeto ggplot2.
#'
#' @examples
#' datos <- data.frame(
#'   grupo = c("España", "Andalucía", "Sierra Mágina"),
#'   p_joven = c(0.15, 0.19, 0.16),
#'   p_adulta = c(0.66, 0.63, 0.63),
#'   p_mayor = c(0.19, 0.18, 0.21))
#' DemBas_diagrama_ternario(datos)
#'
#' @export
DemBas_diagrama_ternario <- function(datos, trayectoria = FALSE,
                                     etiquetas = TRUE,
                                     fuente = NULL, pie = NULL) {
  if (!requireNamespace("ggplot2", quietly = TRUE))
    stop("Se necesita el paquete ggplot2")
  if (is.null(datos$p_joven) || is.null(datos$p_adulta) || is.null(datos$p_mayor))
    stop("`datos` debe tener columnas p_joven, p_adulta y p_mayor")
  if (is.null(datos$grupo)) datos$grupo <- "Serie"
  tot <- datos$p_joven + datos$p_adulta + datos$p_mayor
  if (any(tot <= 0) || any(abs(tot - 1) > 0.02 & abs(tot - 100) > 2))
    stop("Las proporciones deben sumar 1 o 100")
  esc <- ifelse(abs(tot - 100) < abs(tot - 1), 100, 1)
  pj <- datos$p_joven / esc; pa <- datos$p_adulta / esc; pm <- datos$p_mayor / esc
  datos$x <- pa + 0.5 * pj
  datos$y <- (sqrt(3) / 2) * pj
  datos$punto <- if (!is.null(datos$anio) && !trayectoria)
    paste(datos$grupo, datos$anio) else datos$grupo

  tri <- data.frame(x = c(0, 1, 0.5, 0), y = c(0, 0, sqrt(3) / 2, 0))
  rejilla <- do.call(rbind, lapply(seq(0.2, 0.8, by = 0.2), function(pp) {
    rbind(
      data.frame(x = c(0.5 * pp, 1 - 0.5 * pp), y = c(sqrt(3) / 2 * pp, sqrt(3) / 2 * pp), tipo = "joven"),
      data.frame(x = c(pp, pp + 0.5 * (1 - pp)), y = c(0, sqrt(3) / 2 * (1 - pp)), tipo = "adulta"),
      data.frame(x = c(0.5 * (1 - pp), 1 - 0.5 * pp), y = c(sqrt(3) / 2 * (1 - pp), 0), tipo = "mayor"))
  }))
  verts <- data.frame(
    x = c(0.5, 1.02, -0.02), y = c(sqrt(3) / 2 + 0.04, -0.03, -0.03),
    lab = c("0-14", "15-64", "65 y mas"))
  pct <- data.frame(
    x = c(0.5 - 0.06, 0.5 + 0.5 * 0.2 * 0 + 0.02, 0.98, 0.02),
    y = c(sqrt(3) / 2 * 0.2, sqrt(3) / 2 * 0.8, 0.04, 0.04),
    lab = c("20 %", "80 %", "80 % adultos", "80 % mayores"))

  p <- ggplot2::ggplot(datos, ggplot2::aes(x = x, y = y, colour = grupo, shape = grupo)) +
    ggplot2::geom_polygon(data = tri, ggplot2::aes(x = x, y = y),
                          fill = NA, colour = "black", linewidth = 0.7,
                          inherit.aes = FALSE) +
    ggplot2::geom_segment(data = rejilla,
                          ggplot2::aes(x = x, xend = x, y = y, yend = y),
                          colour = "grey80", linewidth = 0.4,
                          inherit.aes = FALSE) +
    ggplot2::geom_point(size = 3) +
    ggplot2::geom_text(data = verts, ggplot2::aes(x = x, y = y, label = lab),
                       inherit.aes = FALSE, size = 4.5, fontface = "bold") +
    ggplot2::coord_fixed(xlim = c(-0.08, 1.08), ylim = c(-0.08, 0.95)) +
    ggplot2::theme_void()

  if (trayectoria) {
    if (is.null(datos$anio)) stop("`trayectoria = TRUE` necesita la columna anio")
    ord <- do.call(rbind, lapply(split(datos, datos$grupo), function(d)
      d[order(d$anio), ]))
    p <- p + ggplot2::geom_path(data = ord,
                                ggplot2::aes(x = x, y = y, group = grupo),
                                linewidth = 0.7, alpha = 0.7)
  }
  if (etiquetas)
    p <- p + ggplot2::geom_text(ggplot2::aes(label = punto),
                                size = 3.6, vjust = -0.9, show.legend = FALSE)
  cap <- paste(c(fuente, pie), collapse = "\n")
  if (nzchar(trimws(cap)))
    p <- p + ggplot2::labs(caption = cap) +
      ggplot2::theme(plot.caption = ggplot2::element_text(hjust = 0.5, size = 10))
  p
}
