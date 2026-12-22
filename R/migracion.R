#
# MATRIZ DE MIGRACIONES (ORIGEN-DESTINO) ------
#

## Mapa de calor de una matriz de migraciones entre territorios, con el
## cálculo de emigrantes, inmigrantes, saldos netos e índice de
## efectividad migratoria. Es el artefacto habitual de los ejercicios de
## migración (Susino 2016, cuadros 8.2, 8.3, 8.6 y 8.7; Vinuesa y Puga
## 2017, cap. 4).


#' Matriz de migraciones: saldos y mapa de calor
#'
#' A partir de una matriz cuadrada origen x destino (la diagonal son los
#' movimientos internos a cada territorio), calcula por territorio los
#' emigrantes (suma de la fila sin la diagonal), los inmigrantes (suma de
#' la columna sin la diagonal), el saldo neto, el volumen de intercambio y
#' el índice de efectividad migratoria
#' (100 x |saldo| / (emigrantes + inmigrantes)), y dibuja la matriz
#' como mapa de calor con los totales marginales.
#'
#' @param matriz Matriz cuadrada numérica con `rownames` = orígenes y
#'   `colnames` = destinos (en el mismo orden). La diagonal contiene los
#'   movimientos internos y se excluye de emigrantes/inmigrantes.
#' @param titulo Título del gráfico (`NULL` = ninguno).
#' @param fuente Texto de fuente al pie.
#' @param pie Texto del pie de figura.
#' @param escala `"lineal"` o `"log"` para el color del mapa de calor
#'   (útil cuando un flujo domina la matriz).
#'
#' @return Lista con `saldos` (data.frame por territorio), `totales`
#'   (flujos totales) y `grafico` (objeto ggplot2 del mapa de calor).
#'
#' @examples
#' m <- matrix(c(900,  20,  30,
#'                15, 800,  40,
#'                25,  35, 700), nrow = 3, byrow = TRUE,
#'             dimnames = list(c("A", "B", "C"), c("A", "B", "C")))
#' r <- DemBas_matriz_migracion(m)
#' r$saldos
#'
#' @export
DemBas_matriz_migracion <- function(matriz, titulo = NULL, fuente = NULL,
                                    pie = NULL, escala = c("lineal", "log")) {
  escala <- match.arg(escala)
  if (!requireNamespace("ggplot2", quietly = TRUE))
    stop("Se necesita el paquete ggplot2")
  matriz <- as.matrix(matriz)
  if (nrow(matriz) != ncol(matriz))
    stop("La matriz debe ser cuadrada (origenes = destinos)")
  if (is.null(rownames(matriz)) || is.null(colnames(matriz)))
    stop("La matriz necesita rownames (origenes) y colnames (destinos)")
  if (!identical(rownames(matriz), colnames(matriz)))
    stop("rownames y colnames deben ser los mismos territorios en el mismo orden")
  if (anyNA(matriz) || any(matriz < 0))
    stop("Los flujos deben ser numeros no negativos y sin NA")

  territorios <- rownames(matriz)
  diagv <- diag(matriz)
  emigrantes <- rowSums(matriz) - diagv
  inmigrantes <- colSums(matriz) - diagv
  saldo <- inmigrantes - emigrantes
  intercambio <- emigrantes + inmigrantes
  efectividad <- ifelse(intercambio > 0, 100 * abs(saldo) / intercambio, 0)
  saldos <- data.frame(
    territorio = territorios,
    emigrantes = unname(emigrantes),
    inmigrantes = unname(inmigrantes),
    saldo_neto = unname(saldo),
    intercambio = unname(intercambio),
    efectividad = unname(efectividad),
    row.names = NULL, stringsAsFactors = FALSE)
  totales <- list(
    migraciones_interiores = sum(matriz) - sum(diagv),
    movimientos_internos = sum(diagv),
    total_flujos = sum(matriz))

  df <- expand.grid(destino = colnames(matriz), origen = rownames(matriz),
                    stringsAsFactors = FALSE)
  df$flujo <- as.vector(matriz)
  df$origen <- factor(df$origen, levels = rev(territorios))
  df$destino <- factor(df$destino, levels = territorios)
  df$color <- if (escala == "log") log1p(df$flujo) else df$flujo
  df$en_diag <- df$origen == df$destino

  p <- ggplot2::ggplot(df, ggplot2::aes(x = destino, y = origen, fill = color)) +
    ggplot2::geom_tile(colour = "white", linewidth = 0.6) +
    ggplot2::geom_text(ggplot2::aes(label = flujo), size = 3.4,
                       colour = ifelse(df$en_diag, "grey30", "black")) +
    ggplot2::scale_x_discrete(position = "top") +
    ggplot2::labs(x = "Destino", y = "Origen",
                  fill = if (escala == "log") "log(1+flujo)" else "Flujo",
                  title = titulo, caption = paste(c(fuente, pie), collapse = "\n")) +
    ggplot2::theme_minimal() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 0),
                   plot.caption = ggplot2::element_text(hjust = 0.5, size = 10))
  if (escala == "log")
    p <- p + ggplot2::scale_fill_gradient(low = "white", high = "steelblue")
  else
    p <- p + ggplot2::scale_fill_gradient(low = "white", high = "steelblue")

  list(saldos = saldos, totales = totales, grafico = p)
}
