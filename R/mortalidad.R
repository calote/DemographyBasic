#' Probabilidad de morir en un intervalo a partir de la tasa de mortalidad
#'
#' Convierte la tasa central de mortalidad de un intervalo de `n` años en la
#' probabilidad de morir dentro de él. A diferencia de [f_tba_nqx()], admite
#' una sola tasa y no trata el último valor como intervalo abierto.
#'
#' @param mx Vector numérico con las tasas de mortalidad en tanto por uno.
#' @param n Amplitud del intervalo en años.
#' @param metodo `"chiodo"`: \eqn{q = nm / (1 + (n-1)m)}; `"lineal"`
#'   (defunciones a mitad del intervalo): \eqn{q = 2nm / (2 + nm)};
#'   `"binomial"` (tasa anual constante): \eqn{q = 1 - (1-m)^n}.
#'
#' @return Vector numérico de probabilidades, de la longitud de `mx`.
#'
#' @examples
#' DemBas_qx_intervalo(0.002, n = 4)
#' DemBas_qx_intervalo(0.002, n = 4, metodo = "binomial")
#'
#' @export
DemBas_qx_intervalo <- function(mx, n, metodo = c("chiodo", "lineal", "binomial")) {
  metodo <- match.arg(metodo)
  stopifnot(is.numeric(mx), is.numeric(n), all(mx >= 0), all(n > 0))
  switch(metodo,
    chiodo = n * mx / (1 + (n - 1) * mx),
    lineal = 2 * n * mx / (2 + n * mx),
    binomial = 1 - (1 - mx)^n
  )
}

#' Edad mediana a la defunción de una tabla de vida
#'
#' Edad a la que ha muerto la mitad de la cohorte, obtenida por interpolación
#' lineal entre las dos edades exactas cuyos supervivientes rodean la mitad de
#' la raíz (`lx[1] / 2`).
#'
#' @param x Vector de edades exactas, creciente.
#' @param lx Supervivientes a cada edad exacta; el primero es la raíz.
#'
#' @return Un número: la edad mediana a la defunción.
#'
#' @examples
#' DemBas_edad_mediana_defuncion(c(0, 85, 90), c(100000, 50707.48, 29340.94))
#'
#' @export
DemBas_edad_mediana_defuncion <- function(x, lx) {
  stopifnot(is.numeric(x), is.numeric(lx), length(x) == length(lx),
            !is.unsorted(x, strictly = TRUE), !is.unsorted(rev(lx)))
  mitad <- lx[1] / 2
  if (min(lx) > mitad) {
    stop("La tabla no llega a la mitad de la ra\u00edz: falta la cola de edades.")
  }
  i <- max(which(lx >= mitad))
  if (i == length(lx)) return(x[i])
  x[i] + (lx[i] - mitad) / (lx[i] - lx[i + 1]) * (x[i + 1] - x[i])
}
