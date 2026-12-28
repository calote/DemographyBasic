#
# DIAGRAMAS DE LEXIS CON VALORES EN LOS TRIÁNGULOS ------
#

## Función para dibujar diagramas de Lexis (edad x periodo) con los valores
## de cada cuadrado repartidos en sus dos triángulos (sobre y bajo la
## diagonal de cohorte), el formato habitual de los ejercicios de Lexis.
## Se basa en LexisPlotR (paquete en Suggests) + ggplot2 + patchwork.


#' Diagrama de Lexis con valores en los triángulos
#'
#' Dibuja uno o varios paneles de Lexis (periodo en el eje x, edad en el
#' eje y, cohortes como diagonales a 45°) colocando los valores de cada
#' cuadrado en sus dos triángulos: el superior izquierdo (`sup_izq`) y el
#' inferior derecho (`inf_der`), separados por la diagonal de su cohorte.
#' Es el formato habitual de los ejercicios de Lexis: defunciones por edad
#' y año, flujos y efectivos, etc. Ejemplos de este tipo de diagramas
#' aparecen en los manuales clásicos de ejercicios de demografía
#' (p. ej. Susino, 2016).
#'
#' Detalles importantes:
#' \itemize{
#'   \item Cada fila de `datos` es un cuadrado: `(anio, anio+1) x
#'     (edad, edad+1)`. Puede haber varios años (rejilla de varios
#'     cuadrados por fila) y varios paneles (columna `panel`).
#'   \item Las diagonales de cohorte que dibuja LexisPlotR son líneas
#'     infinitas y se derraman fuera del panel; aquí se retiran y se
#'     redibujan como segmentos recortados al rectángulo útil, con la
#'     misma geometría.
#'   \item `superficie` sombrea un rectángulo (p. ej. el periodo-edad de
#'     una tasa, o el cuadrado de un suceso); `pasillo = "transversal"`
#'     sombrea la franja vertical de un año (análisis de periodo) y
#'     `pasillo = "longitudinal"` la banda diagonal de una cohorte
#'     (seguimiento de una generación). Son las dos lecturas clásicas del
#'     diagrama de Lexis.
#'   \item `cohortes` escribe los rótulos `G<anio>` a la derecha del panel,
#'     a la altura de cada diagonal.
#' }
#'
#' @param datos Data.frame con:
#'   \describe{
#'     \item{panel}{(Opcional) Nombre del panel (p. ej. "Varones",
#'       "Mujeres"). Si falta, un solo panel sin título interior.}
#'     \item{anio}{(Opcional si se da `anio`.) Año inicial de cada
#'       cuadrado.}
#'     \item{edad}{Edad inferior del cuadrado.}
#'     \item{sup_izq}{Valor del triángulo superior izquierdo (NA = sin
#'       rótulo).}
#'     \item{inf_der}{Valor del triángulo inferior derecho (NA = sin
#'       rótulo).}
#'   }
#' @param anio Año inicial de los cuadrados, si no viene en `datos`.
#' @param aniosEje Vector `c(x0, x1)`: rectángulo dibujado en el eje de
#'   periodo. Por defecto, dos años antes del primero de los datos hasta
#'   1.62 años después del último.
#' @param edades Vector `c(y0, y1)` del eje de edades. Por defecto,
#'   `c(min(edad)-1, max(edad)+3)`.
#' @param cohortes Vector de años de nacimiento para rotular a la derecha
#'   (`G1950`, ...). `NULL` = sin rótulos de cohorte.
#' @param superficie Vector `c(anio0, anio1, edad0, edad1)`: rectángulo a
#'   sombrear. `NULL` = ninguno.
#' @param pasillo `"ninguno"`, `"transversal"` (franja vertical del año o
#'   años de `datos`) o `"longitudinal"` (banda diagonal de la cohorte
#'   `cohorte_resaltada`).
#' @param cohorte_resaltada Año de nacimiento de la cohorte a resaltar en
#'   rojo (y de la banda si `pasillo = "longitudinal"`).
#' @param fuente Texto de fuente al pie (sobre el pie de figura).
#' @param pie Texto del pie de figura.
#' @param pos_sup Posición del valor `sup_izq` dentro del cuadrado, como
#'   `c(desplazamiento en x, desplazamiento en y)` desde su esquina
#'   inferior izquierda. Por defecto `c(0.27, 0.82)`.
#' @param pos_inf Posición del valor `inf_der`. Por defecto
#'   `c(0.72, 0.20)`.
#'
#' @return Un objeto ggplot/patchwork (para imprimir o guardar con
#'   `ggsave()`).
#'
#' @examples
#' ## Datos de ejemplo: defunciones en España en 2011, edades 55 a 60
#' datos22 <- rbind(
#'   data.frame(panel = "Varones", anio = 2011, edad = 60:55,
#'              sup_izq = c(1049, 940, 992, 892, 857, 777),
#'              inf_der = c(1087, 1078, 973, 918, 927, 798)),
#'   data.frame(panel = "Mujeres", anio = 2011, edad = 60:55,
#'              sup_izq = c(422, 454, 410, 385, 395, 315),
#'              inf_der = c(488, 474, 402, 416, 399, 351)))
#' DemBas_lexis_valores(datos22, aniosEje = c(2009, 2012.62),
#'                      edades = c(54, 63), cohortes = 1950:1956)
#'
#' @export
DemBas_lexis_valores <- function(datos, anio = NULL, aniosEje = NULL,
                                 edades = NULL, cohortes = NULL,
                                 superficie = NULL,
                                 pasillo = c("ninguno", "transversal", "longitudinal"),
                                 cohorte_resaltada = NULL,
                                 fuente = NULL, pie = NULL,
                                 pos_sup = c(0.27, 0.82), pos_inf = c(0.72, 0.20)) {
  pasillo <- match.arg(pasillo)
  if (!requireNamespace("LexisPlotR", quietly = TRUE) ||
      !requireNamespace("ggplot2", quietly = TRUE) ||
      !requireNamespace("patchwork", quietly = TRUE))
    stop("Se necesitan los paquetes LexisPlotR, ggplot2 y patchwork. ",
         "Instala con install.packages(c(\"LexisPlotR\", \"ggplot2\", \"patchwork\"))")
  if (is.null(datos$edad) || is.null(datos$sup_izq) || is.null(datos$inf_der))
    stop("`datos` debe tener columnas edad, sup_izq e inf_der (y opcionalmente panel, anio)")
  if (is.null(datos$anio)) {
    if (is.null(anio)) stop("Indica `anio` o incluye la columna anio en datos")
    datos$anio <- anio
  }
  if (is.null(datos$panel)) datos$panel <- "Panel"
  anios_celda <- sort(unique(datos$anio))
  if (is.null(aniosEje)) aniosEje <- c(min(anios_celda) - 2, max(anios_celda) + 1.62)
  if (is.null(edades)) edades <- c(min(datos$edad) - 1, max(datos$edad) + 3)
  X0 <- aniosEje[1]; X1 <- aniosEje[2]; Y0 <- edades[1]; Y1 <- edades[2]
  base <- floor(X0)
  yr_date <- function(x) as.Date(sprintf("%d-01-01", base)) + round((x - base) * 365.25)

  clip_diag <- function(b) {
    pts <- rbind(cbind(x = c(X0, X1), y = c(X0, X1) - b),
                 cbind(x = c(Y0, Y1) + b, y = c(Y0, Y1)))
    ok <- pts[, "x"] >= X0 & pts[, "x"] <= X1 & pts[, "y"] >= Y0 & pts[, "y"] <= Y1
    pts <- pts[ok, , drop = FALSE]
    if (nrow(pts) < 2) return(NULL)
    pts <- pts[order(pts[, "x"]), , drop = FALSE]
    data.frame(x = yr_date(pts[1, "x"]), xend = yr_date(pts[nrow(pts), "x"]),
               y = pts[1, "y"], yend = pts[nrow(pts), "y"], cohorte = b)
  }
  bs <- seq(floor(X0 - Y1) + 1, floor(X1 - Y0))
  diags <- do.call(rbind, lapply(bs, clip_diag))

  clip_poly <- function(poly) {
    clip1 <- function(poly, inside, intersect) {
      if (nrow(poly) == 0) return(poly)
      out <- poly[0, , drop = FALSE]
      prev <- poly[nrow(poly), ]; prev_in <- inside(prev)
      for (i in seq_len(nrow(poly))) {
        cur <- poly[i, ]; cur_in <- inside(cur)
        if (cur_in) {
          if (!prev_in) out <- rbind(out, intersect(prev, cur))
          out <- rbind(out, cur)
        } else if (prev_in) {
          out <- rbind(out, intersect(prev, cur))
        }
        prev <- cur; prev_in <- cur_in
      }
      out
    }
    ix <- function(a, b, x0) { t <- (x0 - a[1]) / (b[1] - a[1]); c(x0, a[2] + t * (b[2] - a[2])) }
    ix2 <- function(a, b, x1) { t <- (x1 - a[1]) / (b[1] - a[1]); c(x1, a[2] + t * (b[2] - a[2])) }
    iy <- function(a, b, y0) { t <- (y0 - a[2]) / (b[2] - a[2]); c(a[1] + t * (b[1] - a[1]), y0) }
    iy2 <- function(a, b, y1) { t <- (y1 - a[2]) / (b[2] - a[2]); c(a[1] + t * (b[1] - a[1]), y1) }
    poly <- clip1(poly, function(p) p[1] >= X0, function(a, b) ix(a, b, X0))
    poly <- clip1(poly, function(p) p[1] <= X1, function(a, b) ix2(a, b, X1))
    poly <- clip1(poly, function(p) p[2] >= Y0, function(a, b) iy(a, b, Y0))
    poly <- clip1(poly, function(p) p[2] <= Y1, function(a, b) iy2(a, b, Y1))
    poly
  }

  panel_lexis <- function(d, titulo) {
    p <- LexisPlotR::lexis_grid(year_start = base, year_end = floor(X1),
                                age_start = Y0, age_end = Y1, force_equal = FALSE)
    p$layers <- p$layers[!sapply(p$layers, function(l) inherits(l$geom, "GeomAbline"))]
    labs <- rbind(
      data.frame(x = yr_date(d$anio + pos_sup[1]), y = d$edad + pos_sup[2], lab = d$sup_izq),
      data.frame(x = yr_date(d$anio + pos_inf[1]), y = d$edad + pos_inf[2], lab = d$inf_der))
    labs <- labs[!is.na(labs$lab), ]
    horizontales <- data.frame(y = seq(Y0 + 1, Y1 - 1))
    verticales <- data.frame(x = yr_date(sort(unique(c(d$anio, max(d$anio) + 1)))))
    breaks_x <- if (length(anios_celda) == 1) min(anios_celda) else sort(unique(c(anios_celda, max(anios_celda) + 1)))
    p <- p +
      ggplot2::scale_x_date(breaks = yr_date(breaks_x),
                            labels = as.character(breaks_x), expand = c(0, 0)) +
      ggplot2::scale_y_continuous(breaks = seq(Y0, Y1 - 1), expand = c(0, 0))
    if (!is.null(superficie))
      p <- p + ggplot2::annotate("rect", xmin = yr_date(superficie[1]), xmax = yr_date(superficie[2]),
                                 ymin = superficie[3], ymax = superficie[4],
                                 fill = "grey40", alpha = 0.25)
    if (pasillo == "transversal")
      p <- p + ggplot2::annotate("rect", xmin = yr_date(min(d$anio)), xmax = yr_date(max(d$anio) + 1),
                                 ymin = Y0, ymax = Y1, fill = "grey40", alpha = 0.22)
    if (pasillo == "longitudinal") {
      if (is.null(cohorte_resaltada))
        stop("pasillo = \"longitudinal\" necesita `cohorte_resaltada`")
      b <- cohorte_resaltada
      poly <- clip_poly(rbind(c(X0, X0 - b), c(X1, X1 - b), c(X1, X1 - b - 1), c(X0, X0 - b - 1)))
      if (nrow(poly) >= 3)
        p <- p + ggplot2::geom_polygon(data = data.frame(x = yr_date(poly[, 1]), y = poly[, 2]),
                                       ggplot2::aes(x = x, y = y),
                                       fill = "grey40", alpha = 0.25, colour = NA)
    }
    p <- p +
      ggplot2::geom_segment(data = diags, ggplot2::aes(x = x, xend = xend, y = y, yend = yend),
                            linewidth = 0.45, colour = "black") +
      ggplot2::geom_segment(data = horizontales,
                            ggplot2::aes(x = yr_date(X0), xend = yr_date(X1), y = y, yend = y),
                            linewidth = 0.55, colour = "black") +
      ggplot2::geom_segment(data = verticales,
                            ggplot2::aes(x = x, xend = x, y = Y0, yend = Y1),
                            linewidth = 0.55, colour = "black") +
      ggplot2::geom_segment(ggplot2::aes(x = yr_date(X0), xend = yr_date(X0), y = Y0, yend = Y1),
                            linewidth = 1.0, colour = "black") +
      ggplot2::geom_segment(ggplot2::aes(x = yr_date(X0), xend = yr_date(X1), y = Y0, yend = Y0),
                            linewidth = 1.0, colour = "black") +
      ggplot2::geom_text(data = labs, ggplot2::aes(x = x, y = y, label = lab),
                         size = 4.2, colour = "black") +
      ggplot2::coord_fixed(ratio = 365.25,
                           xlim = c(yr_date(X0), yr_date(X1 + 0.83)),
                           ylim = c(Y0, Y1)) +
      ggplot2::theme(panel.grid.major = ggplot2::element_blank(),
                     panel.grid.minor = ggplot2::element_blank(),
                     panel.background = ggplot2::element_blank(),
                     panel.border = ggplot2::element_blank(),
                     axis.line = ggplot2::element_blank(),
                     axis.ticks.x = ggplot2::element_line(colour = "black", linewidth = 0.4),
                     axis.ticks.y = ggplot2::element_blank(),
                     axis.ticks.length.x = ggplot2::unit(4, "pt"),
                     axis.text.x = ggplot2::element_text(size = 13, colour = "black"),
                     axis.text.y = ggplot2::element_text(size = 12, colour = "black"),
                     plot.margin = ggplot2::margin(t = 8, r = 10, b = 6, l = 6))
    if (!is.null(cohorte_resaltada)) {
      seg <- diags[diags$cohorte == cohorte_resaltada, ]
      if (nrow(seg) == 1)
        p <- p + ggplot2::geom_segment(data = seg,
                                       ggplot2::aes(x = x, xend = xend, y = y, yend = yend),
                                       linewidth = 1.3, colour = "#c00000")
    }
    if (!is.null(titulo) && titulo != "Panel")
      p <- p + ggplot2::annotate("text", x = yr_date(X0 + 0.10), y = Y1 - 1.32,
                                 label = titulo, hjust = 0, size = 4.4)
    if (!is.null(cohortes)) {
      ylab <- floor(max(d$anio) + 1) - cohortes
      keep <- ylab >= Y0 & ylab <= Y1 - 1
      if (any(keep))
        p <- p + ggplot2::geom_text(
          data = data.frame(x = yr_date(X1 + 0.10), y = ylab[keep],
                            lab = paste0("G", cohortes[keep])),
          ggplot2::aes(x = x, y = y, label = lab), hjust = 0, size = 4.2, colour = "black")
    }
    p
  }

  paneles <- unique(as.character(datos$panel))
  plots <- lapply(paneles, function(pc)
    panel_lexis(datos[as.character(datos$panel) == pc, ], pc))
  fig <- if (length(plots) == 1) plots[[1]] else patchwork::wrap_plots(plots, nrow = 1)
  cap <- paste(c(fuente, pie), collapse = "\n")
  if (nzchar(trimws(cap)))
    fig <- fig + patchwork::plot_annotation(
      caption = cap,
      theme = ggplot2::theme(plot.caption = ggplot2::element_text(
        hjust = 0.5, size = 11, lineheight = 1.15)))
  fig
}

#' Diagrama de Lexis esquematico (periodo, edad y cohorte)
#'
#' Dibuja el esquema vacio de un diagrama de Lexis: la franja vertical de un
#' periodo sombreada, las horizontales de edad, las diagonales de cohorte a
#' 45 grados y una cohorte resaltada en rojo. Sirve para situar stocks
#' (puntos y lineas), flujos (areas) y diagonales de generacion antes de
#' construir cualquier tasa. Es la version ligera (solo ggplot2) frente a
#' [DemBas_lexis_valores()], que dibuja valores en los triangulos con
#' LexisPlotR.
#'
#' @param ano Anno central: la vertical sombreada es el periodo
#'   `[ano, ano + 1)`.
#' @param cohorte Anno de nacimiento de la cohorte resaltada.
#' @param aniosEje Vector `c(min, max)` del eje de periodo.
#' @param edades Vector `c(min, max)` del eje de edad.
#' @param titulo Titulo del grafico. Por defecto se construye como
#'   `"Diagrama de Lexis · cohorte <cohorte>"`.
#'
#' @return Un objeto ggplot (imprimible o guardable con `ggsave()`).
#' @export
#'
#' @examples
#' DemBas_lexis_ggplot2()
#' DemBas_lexis_ggplot2(ano = 2011, cohorte = 1950)
DemBas_lexis_ggplot2 <- function(ano = 2024, cohorte = 1960,
                                 aniosEje = c(ano - 30, ano + 10),
                                 edades = c(0, 100), titulo = NULL) {
  if (is.null(titulo))
    titulo <- sprintf("Diagrama de Lexis \u00b7 cohorte %d", cohorte)
  edades_grid <- seq(edades[1], edades[2], by = 10)
  anios_grid <- seq(aniosEje[1], aniosEje[2], by = 5)
  interceptos <- seq(ano - 100, ano + 30, by = 10)
  ggplot2::ggplot() +
    ggplot2::geom_rect(
      data = data.frame(xmin = ano, xmax = ano + 1,
                        ymin = edades[1], ymax = edades[2]),
      ggplot2::aes(xmin = .data$xmin, xmax = .data$xmax,
                   ymin = .data$ymin, ymax = .data$ymax),
      fill = "#DBEAFE", alpha = 0.8) +
    ggplot2::geom_hline(yintercept = edades_grid,
                        colour = "grey75", linewidth = 0.4) +
    ggplot2::geom_vline(xintercept = anios_grid,
                        colour = "grey75", linewidth = 0.4) +
    ggplot2::geom_abline(slope = 1, intercept = interceptos,
                         colour = "grey65", linewidth = 0.5,
                         linetype = "dashed") +
    ggplot2::geom_abline(slope = 1, intercept = -cohorte,
                         colour = "#DC2626", linewidth = 1.2) +
    ggplot2::geom_text(data = data.frame(x = ano + 0.5,
                                         y = mean(edades)),
                       ggplot2::aes(x, y),
                       label = sprintf("Periodo %d", ano),
                       colour = "#1D4ED8", angle = 90, vjust = -0.5,
                       size = 3.5) +
    ggplot2::coord_cartesian(xlim = aniosEje, ylim = edades) +
    ggplot2::labs(title = titulo,
                  x = "Tiempo (a\u00f1o)", y = "Edad exacta") +
    ggplot2::theme_minimal(base_size = 12)
}
