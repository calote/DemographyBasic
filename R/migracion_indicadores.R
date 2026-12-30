#
# INDICADORES DE MIGRACIONES ------
#
## Procedimientos complementarios a R/migracion.R: saldo por ecuacion
## compensatoria, aloctonia, tasas intercensales por supervivencia,
## indicadores derivados de la matriz origen-destino y tabla abreviada
## de migracion (calendario, intensidad y edad media).
## Ejercicios de referencia: temas 6 (E6.1-E6.5) de los apuntes.


#' Saldo migratorio por la ecuación compensatoria
#'
#' Estima el saldo migratorio (emigrantes menos inmigrantes, con signo
#' positivo cuando la inmigración supera a la emigración) a partir de dos
#' censos o padrones y del movimiento natural de la población:
#' `SM = (P_fin - P_inicio) - (Nac - Def)`, donde `P_fin - P_inicio` es el
#' crecimiento total y `Nac - Def` el crecimiento natural. La tasa neta de
#' migración anualizada se calcula con
#' \code{\link{DemBas_dem_TasaBruta_t}}(`SM / anios`,
#' `(P_inicio + P_fin) / 2`), es decir, tantos por mil y año sobre la
#' población media del periodo.
#'
#' @param P_inicio Población residente al inicio del periodo (escalar o
#'   vector numérico).
#' @param P_fin Población residente al final del periodo (misma longitud
#'   que `P_inicio`, o escalar).
#' @param Nac Nacimientos ocurridos durante el periodo.
#' @param Def Defunciones ocurridas durante el periodo.
#' @param anios Duración del periodo en años (escalar positivo; por defecto
#'   1, para periodos anuales; 4 para el cuatrienio 2000-2004).
#'
#' @return Lista de cuatro vectores numéricos de la misma longitud:
#'   \describe{
#'     \item{saldo}{Saldo migratorio total del periodo, `SM`.}
#'     \item{tasa_neta}{Tasa de migración neta anualizada, por cada 1000
#'       habitantes y año (`sm`).}
#'     \item{crecimiento_natural}{`Nac - Def`.}
#'     \item{crecimiento_total}{`P_fin - P_inicio`.}
#'   }
#'
#' @examples
#' #Cuatrienio 2000-2004, Espana (Cuadro 1 del tema 6)
#' r <- DemBas_saldo_migratorio(40499791, 43197684,
#'                              Nac = sum(c(397632, 406380, 418846, 441881)),
#'                              Def = sum(c(360391, 360131, 368618, 384828)),
#'                              anios = 4)
#' r$saldo
#' round(r$tasa_neta, 2)
#'
#' @export
DemBas_saldo_migratorio <- function(P_inicio, P_fin, Nac, Def, anios = 1) {
  args <- list(P_inicio = P_inicio, P_fin = P_fin, Nac = Nac, Def = Def)
  if (!all(vapply(args, function(x) is.numeric(x) && !anyNA(x), logical(1))))
    stop("P_inicio, P_fin, Nac y Def deben ser vectores numericos sin NA")
  n <- max(vapply(args, length, integer(1)))
  if (!all(vapply(args, function(x) length(x) %in% c(1L, n), logical(1))))
    stop("P_inicio, P_fin, Nac y Def deben tener la misma longitud o ser escalares")
  if (!is.numeric(anios) || length(anios) != 1L || !is.finite(anios) || anios <= 0)
    stop("`anios` debe ser un numero positivo")
  P_inicio <- rep_len(P_inicio, n)
  P_fin <- rep_len(P_fin, n)
  Nac <- rep_len(Nac, n)
  Def <- rep_len(Def, n)
  pob_media <- (P_inicio + P_fin) / 2
  if (any(pob_media <= 0))
    stop("La poblacion media (P_inicio + P_fin) / 2 debe ser positiva")
  crecimiento_natural <- Nac - Def
  crecimiento_total <- P_fin - P_inicio
  saldo <- crecimiento_total - crecimiento_natural
  tasa_neta <- DemBas_dem_TasaBruta_t(saldo / anios, pob_media)
  list(saldo = saldo,
       tasa_neta = tasa_neta,
       crecimiento_natural = crecimiento_natural,
       crecimiento_total = crecimiento_total)
}


#' Índice de aloctonía
#'
#' Proporción (en porcentaje) de la población residente que ha nacido fuera
#' del territorio de residencia, según el criterio de Campoamargo:
#' `IA = 100 * Nacidos_fuera / P_total`. Es vectorial, de modo que permite
#' comparar un país y sus distritos o comarcas en una sola llamada.
#'
#' @param P_total Población total residente (escalar o vector numérico
#'   positivo).
#' @param Nacidos_fuera Población nacida fuera del territorio (misma
#'   longitud que `P_total`, o escalar).
#'
#' @return Vector numérico con el índice de aloctonía en porcentaje.
#'
#' @examples
#' #Espana, Censo de 2001 (E6.3)
#' DemBas_indice_aloctonia(40847371, 2172201)
#' #Varios distritos de Madrid
#' DemBas_indice_aloctonia(c(123725, 132893),
#'                         c(24180, 15454))
#'
#' @export
DemBas_indice_aloctonia <- function(P_total, Nacidos_fuera) {
  if (!is.numeric(P_total) || !is.numeric(Nacidos_fuera) ||
      anyNA(P_total) || anyNA(Nacidos_fuera))
    stop("P_total y Nacidos_fuera deben ser vectores numericos sin NA")
  n <- max(length(P_total), length(Nacidos_fuera))
  if (!length(P_total) %in% c(1L, n) || !length(Nacidos_fuera) %in% c(1L, n))
    stop("P_total y Nacidos_fuera deben tener la misma longitud o ser escalares")
  P_total <- rep_len(P_total, n)
  Nacidos_fuera <- rep_len(Nacidos_fuera, n)
  if (any(P_total <= 0))
    stop("P_total debe ser estrictamente positivo")
  if (any(Nacidos_fuera < 0))
    stop("Nacidos_fuera no puede ser negativo")
  100 * Nacidos_fuera / P_total
}


#' Tasas específicas de migración neta por edad entre dos censos
#'
#' Estimación intercensal de la población esperada en cada grupo de edad
#' mediante probabilidades perspectivas de supervivencia y de las tasas
#' específicas anualizadas de migración neta, siguiendo el método del
#' ejercicio E6.2 (Guadalajara y Cuenca, 1991-2001).
#'
#' **Criterio de los nacimientos y del primer grupo de edad.** Los
#' nacimientos anuales `Nac` se ajustan al periodo real comprendido entre
#' ambos censos: `N_adj = momentos[1] * Nac[1] + sum(Nac[2:(m-1)]) +
#' momentos[2] * Nac[m]`, donde `m = length(Nac)` y `momentos[1]`,
#' `momentos[2]` son las fracciones de los años extremos incluidas en el
#' intercensal (p. ej. `c(10/12, 10/12)` para censos de 1-3-1991 y
#' 1-11-2001). La población esperada del **primer grupo** (0-9 años) es
#' `P_esp[1] = N_adj * Sx[1]`: los nacimientos ajustados, incluida la
#' proporción `momentos[2]` del último año, se reducen por la probabilidad
#' de supervivencia de los nacidos `Sx[1]`. En el resto de grupos
#' cerrados `k = 2, ..., G-1` se aplica la supervivencia de la cohorte
#' diez años menor: `P_esp[k] = P91[k-1] * Sx[k]`; en el grupo abierto
#' final se agrupan los dos grupos más antiguos de 1991:
#' `P_esp[G] = (P91[G-1] + P91[G]) * Sx[G]`.
#'
#' El saldo es `SM = P01 - P_esp` y la tasa específica anualizada es
#' `tasa = (SM / anios) / P_media * 1000`, con `P_media =
#' (cohorte_inicial + P01) / 2`, donde `cohorte_inicial` es `N_adj` en el
#' primer grupo, `P91[k-1]` en los cerrados y `P91[G-1] + P91[G]` en el
#' abierto (denominador de cohorte, no de grupo calendario).
#'
#' @param P91 Vector numérico con la población por grupo de edad en el
#'   primer censo (longitud G >= 2).
#' @param P01 Vector numérico con la población por grupo de edad en el
#'   segundo censo (misma longitud que `P91`).
#' @param Nac Vector numérico con los nacimientos de cada año natural
#'   comprendido entre los dos censos, incluidos los años extremos
#'   (longitud >= 3).
#' @param Sx Vector numérico de longitud G con las probabilidades de
#'   supervivencia: `Sx[1]` de los nacidos hasta el primer grupo,
#'   `Sx[k]` de `P91[k-1]` al grupo `k` en 2001, y `Sx[G]` de los dos
#'   grupos mayores de 1991 al grupo abierto final.
#' @param momentos Vector numérico de longitud 2 con las fracciones de los
#'   nacimientos del primer y del último año que corresponden al
#'   intercensal.
#' @param anios Duración del intercensal en años (escalar positivo; 10 en
#'   el ejemplo 1991-2001).
#'
#' @return Lista con `nacimientos_ajustados` (`N_adj`), `tabla`
#'   (data.frame con `grupo`, `P_esp`, `SM`, `P_media` y `tasa`, en tantos
#'   por mil y año), `SM` (vector numérico de saldos) y `tasa`
#'   (vector numérico de tasas).
#'
#' @examples
#' #Guadalajara 1991-2001 (E6.2): censos de 1-3-1991 y 1-11-2001
#' P91 <- c(15379, 20770, 22428, 19771, 14549, 15415, 18171, 12046, 7064)
#' P01 <- c(17200, 18576, 25470, 29563, 24385, 16934, 15969, 16234, 8620)
#' Nac <- c(1359, 1448, 1384, 1358, 1413, 1426, 1454, 1471, 1588, 1773, 1740)
#' Sx <- c(0.9956, 0.9980, 0.9949, 0.9914, 0.9843,
#'         0.9670, 0.9252, 0.8166, 0.3985)
#' r <- DemBas_tasas_migracion_supervivencia(P91, P01, Nac, Sx,
#'                                           momentos = c(10/12, 10/12))
#' round(r$tabla$tasa, 2)
#'
#' @export
DemBas_tasas_migracion_supervivencia <- function(P91, P01, Nac, Sx,
                                                 momentos = c(10/12, 11/12),
                                                 anios = 10) {
  for (nm in c("P91", "P01", "Nac", "Sx")) {
    v <- get(nm)
    if (!is.numeric(v) || anyNA(v) || any(v < 0))
      stop("`", nm, "` debe ser un vector numerico no negativo sin NA")
  }
  G <- length(P91)
  if (G < 2L || length(P01) != G || length(Sx) != G)
    stop("P91, P01 y Sx deben tener la misma longitud (>= 2)")
  if (length(Nac) < 3L)
    stop("`Nac` debe contener al menos tres anios (inicial, intermedios y final)")
  if (!is.numeric(momentos) || length(momentos) != 2L ||
      anyNA(momentos) || any(momentos < 0) || any(momentos > 1))
    stop("`momentos` debe ser un vector numerico de longitud 2 en [0, 1]")
  if (!is.numeric(anios) || length(anios) != 1L || !is.finite(anios) || anios <= 0)
    stop("`anios` debe ser un numero positivo")

  m <- length(Nac)
  N_adj <- momentos[1] * Nac[1] + sum(Nac[2:(m - 1)]) + momentos[2] * Nac[m]
  cohorte_ini <- numeric(G)
  P_esp <- numeric(G)
  cohorte_ini[1] <- N_adj
  P_esp[1] <- N_adj * Sx[1]
  if (G > 2L) {
    cohorte_ini[2:(G - 1)] <- P91[1:(G - 2)]
    P_esp[2:(G - 1)] <- cohorte_ini[2:(G - 1)] * Sx[2:(G - 1)]
  }
  cohorte_ini[G] <- P91[G - 1] + P91[G]
  P_esp[G] <- cohorte_ini[G] * Sx[G]

  SM <- P01 - P_esp
  P_media <- (cohorte_ini + P01) / 2
  tasa <- DemBas_dem_TasaBruta_t(SM / anios, P_media)
  grupos <- names(P01)
  if (is.null(grupos)) grupos <- names(P91)
  if (is.null(grupos)) grupos <- as.character(seq_len(G))
  tabla <- data.frame(grupo = grupos,
                      P_esp = unname(P_esp),
                      SM = unname(SM),
                      P_media = unname(P_media),
                      tasa = unname(tasa),
                      stringsAsFactors = FALSE)
  list(nacimientos_ajustados = N_adj,
       tabla = tabla,
       SM = stats::setNames(unname(SM), grupos),
       tasa = stats::setNames(unname(tasa), grupos))
}


#' Indicadores derivados de una matriz de migraciones
#'
#' Amplía \code{\link{DemBas_matriz_migracion}} con los indicadores
#' territoriales y de corrientes que requieren población, calculados a
#' partir de una matriz cuadrada `M` de flujos origen (filas) x destino
#' (columnas), con la diagonal de permanecientes.
#'
#' **Indicadores por territorio** (para cada territorio `j`, con
#' `d_j = M[j, j]`):
#' \describe{
#'   \item{Emigrantes e inmigrantes}{`E = rowSums(M) - diag(M)`;
#'     `I = col_tot - diag(M) - Exterior`, donde `col_tot` es `P01` si se
#'     proporciona y `colSums(M)` en caso contrario, y `Exterior` es un
#'     vector con nombre por destino de los flujos no interterritoriales
#'     (p. ej. «No es aplicable»: nacidos durante el intercensal) que
#'     deben deducirse de las columnas; si no se da, se resta 0.}
#'   \item{Saldo e intercambio}{`SM = I - E`;
#'     `intercambio = E + I`.}
#'   \item{Proporciones}{`prop_emigracion = 100 * E / P91`;
#'     `prop_inmigracion = 100 * I / P01` (o sobre `P91` si falta `P01`).}
#'   \item{Tasas anualizadas (por mil)}{`e = 1000 * (E / anios) / P91`,
#'     `i = 1000 * (I / anios) / P91` (población inicial de referencia);
#'     `P_media = (P91 + P01) / 2` (o `P91` si falta `P01`);
#'     `mb = 1000 * (E + I) / (anios * P_media)` (tasa bruta de intercambio)
#'     y `mn = 1000 * SM / (anios * P_media)` (tasa neta).}
#'   \item{Efectividad}{`100 * abs(SM) / (E + I)` (0 si no hay
#'     intercambio).}
#'   \item{Índice de atracción}{`PI = (I / I_total) / (P91 / P_total)`,
#'     cuota de inmigrantes respecto a la cuota de población; equivale a
#'     `i / i_total` con `i_total = 1000 * (I_total / anios) / P_total`.}
#'   \item{Índice de migración diferencial}{`d = e / e_total - 1`, con
#'     `e_total = 1000 * (E_total / anios) / P_total`.}
#' }
#' `E_total = sum(E)`, `I_total = sum(I)` y `P_total = sum(P91)` (o
#' `sum(P01)` si falta `P91`). Si no se facilita ni `P91` ni `P01`, los
#' indicadores que requieren población se devuelven como `NA_real_`.
#'
#' **Corrientes (pares ordenados `i -> j`, `i != j`).** Usando
#' `p_fin = P01` (o `P91` si falta `P01`) se calculan:
#' `mE = 1000 * M[i,j] / (p_fin[i] - I[i] + E[i])` (tasa de emigración
#' parcial, con denominador la población de 1991 reconstruida desde el
#' censo final); `mI = 1000 * M[i,j] / p_fin[j]` (tasa de inmigración
#' parcial); `TBI = 1000 * (M[i,j] + M[j,i]) / (p_fin[i] + p_fin[j])`
#' (tasa bruta de intercambio); `TNI = 1000 * (M[i,j] - M[j,i]) /
#' (p_fin[i] + p_fin[j])` (tasa neta de intercambio) e
#' `IC = (M[i,j] - M[j,i]) / (M[i,j] + M[j,i])` (índice de compensación).
#'
#' @param M Matriz cuadrada numérica con `rownames` = orígenes y
#'   `colnames` = destinos en el mismo orden; la diagonal son los
#'   permanecientes.
#' @param P91 Vector numérico con nombre (o en el orden de `rownames(M)`)
#'   de la población al inicio del periodo.
#' @param P01 Vector numérico con nombre (o en el orden de `colnames(M)`)
#'   de la población al final del periodo; si se omite, se usa `P91`.
#' @param Nac Vector opcional de nacimientos por territorio. Se valida y
#'   conserva como metadatos, pero no interviene en las fórmulas de los
#'   indicadores (los nacidos durante el intercensal se excluyen mediante
#'   `Exterior`).
#' @param Exterior Vector numérico con nombre por territorio (o en el
#'   orden de los territorios) con los flujos de columna procedentes del
#'   exterior o no aplicables que deben restarse para obtener `I`.
#' @param anios Duración del periodo en años (escalar positivo; 10 por
#'   defecto para el intercensal 1991-2001).
#'
#' @return Lista con `territorios` (vector de nombres), `indicadores`
#'   (data.frame por territorio), `totales` (`E_total`, `I_total`,
#'   `P_total`, `e_total`, `i_total`, `SM_total`) y `corrientes`
#'   (data.frame con una fila por par ordenado `i != j` y columnas `origen`,
#'   `destino`, `M_ij`, `M_ji`, `mE`, `mI`, `TBI`, `TNI`, `IC`).
#'
#' @examples
#' m <- matrix(c(900, 20, 30,
#'                15, 800, 40,
#'                25, 35, 700), nrow = 3, byrow = TRUE,
#'             dimnames = list(c("A", "B", "C"), c("A", "B", "C")))
#' r <- DemBas_indicadores_matriz_migracion(
#'   m, P91 = c(A = 1000, B = 900, C = 800),
#'   P01 = c(A = 940, B = 875, C = 785),
#'   Exterior = c(A = 10, B = 0, C = 5))
#' r$indicadores
#' head(r$corrientes)
#'
#' @export
DemBas_indicadores_matriz_migracion <- function(M, P91 = NULL, P01 = NULL,
                                                Nac = NULL, Exterior = NULL,
                                                anios = 10) {
  M <- as.matrix(M)
  if (!is.numeric(M) || nrow(M) != ncol(M))
    stop("`M` debe ser una matriz numerica cuadrada")
  if (is.null(rownames(M)) || is.null(colnames(M)))
    stop("`M` necesita rownames (origenes) y colnames (destinos)")
  if (!identical(rownames(M), colnames(M)))
    stop("rownames y colnames deben ser los mismos territorios en el mismo orden")
  if (anyNA(M) || any(M < 0))
    stop("Los flujos de `M` deben ser numeros no negativos y sin NA")
  if (!is.numeric(anios) || length(anios) != 1L || !is.finite(anios) || anios <= 0)
    stop("`anios` debe ser un numero positivo")
  territorios <- rownames(M)
  G <- length(territorios)
  diagv <- diag(M)
  E <- rowSums(M) - diagv
  col_tot <- if (!is.null(P01)) P01 else colSums(M)
  ext <- rep(0, G)
  if (!is.null(Exterior)) {
    if (!is.numeric(Exterior) || anyNA(Exterior) || any(Exterior < 0))
      stop("`Exterior` debe ser un vector numerico no negativo sin NA")
    if (!is.null(names(Exterior))) {
      if (!setequal(names(Exterior), territorios))
        stop("Los nombres de `Exterior` deben coincidir con los territorios de `M`")
      ext <- unname(Exterior[territorios])
    } else {
      if (length(Exterior) != G)
        stop("`Exterior` debe tener la misma longitud que los territorios de `M`")
      ext <- unname(Exterior)
    }
  }
  I <- unname(col_tot) - unname(diagv) - ext
  if (any(I < 0))
    stop("Los inmigrantes resultan negativos; revise P01 y Exterior")
  SM <- I - E
  intercambio <- E + I
  efectividad <- ifelse(intercambio > 0, 100 * abs(SM) / intercambio, 0)

  check_pob <- function(x, nm) {
    if (is.null(x)) return(NULL)
    if (!is.numeric(x) || anyNA(x) || any(x < 0))
      stop("`", nm, "` debe ser un vector numerico no negativo sin NA")
    if (!is.null(names(x))) {
      if (!setequal(names(x), territorios))
        stop("Los nombres de `", nm, "` deben coincidir con los territorios de `M`")
      return(unname(x[territorios]))
    }
    if (length(x) != G)
      stop("`", nm, "` debe tener la misma longitud que los territorios de `M`")
    unname(x)
  }
  P91 <- check_pob(P91, "P91")
  P01 <- check_pob(P01, "P01")
  Nac <- check_pob(Nac, "Nac")

  tasa <- function(num, den) ifelse(den > 0, 1000 * num / den, NA_real_)
  if (!is.null(P91) && any(P91 <= 0))
    stop("`P91` debe ser estrictamente positivo")
  if (!is.null(P01) && any(P01 <= 0))
    stop("`P01` debe ser estrictamente positivo")
  p_ini <- P91
  p_fin <- if (!is.null(P01)) P01 else P91
  p_med <- if (!is.null(P91) && !is.null(P01)) (P91 + P01) / 2 else p_ini

  prop_emi <- prop_ini <- e <- i <- mb <- mn <- rep(NA_real_, G)
  atraccion <- dif <- rep(NA_real_, G)
  if (!is.null(p_ini)) {
    prop_emi <- 100 * E / p_ini
    prop_ini <- 100 * I / p_fin
    e <- tasa(E / anios, p_ini)
    i <- tasa(I / anios, p_ini)
    mb <- tasa((E + I) / anios, p_med)
    mn <- tasa(SM / anios, p_med)
    E_total <- sum(E)
    I_total <- sum(I)
    P_total <- sum(p_ini)
    e_total <- tasa(E_total / anios, P_total)
    i_total <- tasa(I_total / anios, P_total)
    atraccion <- if (I_total > 0 && P_total > 0)
      (I / I_total) / (p_ini / P_total) else rep(NA_real_, G)
    dif <- if (is.finite(e_total) && e_total > 0)
      e / e_total - 1 else rep(NA_real_, G)
  } else {
    E_total <- sum(E)
    I_total <- sum(I)
    P_total <- NA_real_
    e_total <- i_total <- NA_real_
  }

  indicadores <- data.frame(
    territorio = territorios,
    P91 = if (is.null(P91)) rep(NA_real_, G) else P91,
    P01 = if (is.null(P01)) rep(NA_real_, G) else P01,
    P_media = if (is.null(p_med)) rep(NA_real_, G) else p_med,
    E = unname(E),
    I = unname(I),
    SM = unname(SM),
    intercambio = unname(intercambio),
    prop_emigracion = prop_emi,
    prop_inmigracion = prop_ini,
    e = e,
    i = i,
    mb = mb,
    mn = mn,
    efectividad = unname(efectividad),
    indice_atraccion = atraccion,
    migracion_diferencial = dif,
    row.names = NULL, stringsAsFactors = FALSE)

  corrientes <- NULL
  if (!is.null(p_ini)) {
    pares <- expand.grid(i = seq_len(G), j = seq_len(G))
    pares <- pares[pares$i != pares$j, , drop = FALSE]
    ii <- pares$i
    jj <- pares$j
    denE <- p_fin[ii] - I[ii] + E[ii]
    denP <- p_fin[ii] + p_fin[jj]
    Mij <- M[cbind(ii, jj)]
    Mji <- M[cbind(jj, ii)]
    corrientes <- data.frame(
      origen = territorios[ii],
      destino = territorios[jj],
      M_ij = unname(Mij),
      M_ji = unname(Mji),
      mE = ifelse(denE > 0, 1000 * Mij / denE, NA_real_),
      mI = ifelse(p_fin[jj] > 0, 1000 * Mij / p_fin[jj], NA_real_),
      TBI = ifelse(denP > 0, 1000 * (Mij + Mji) / denP, NA_real_),
      TNI = ifelse(denP > 0, 1000 * (Mij - Mji) / denP, NA_real_),
      IC = ifelse((Mij + Mji) > 0, (Mij - Mji) / (Mij + Mji), NA_real_),
      row.names = NULL, stringsAsFactors = FALSE)
  }

  list(territorios = territorios,
       indicadores = indicadores,
       totales = list(E_total = E_total, I_total = I_total, P_total = P_total,
                      e_total = e_total, i_total = i_total,
                      SM_total = I_total - E_total),
       corrientes = corrientes)
}


#' Tabla abreviada de migración: intensidad, edad media y calendario
#'
#' Construye la tabla abreviada de migración análoga a
#' \code{\link{DemBas_tablavida_abreviada}} a partir de la población por
#' grupo de edad (`nPx`) y de los migrantes observados en el periodo
#' (`Mx`), y calcula la intensidad migratoria, la edad media a la
#' migración y (opcionalmente) el gráfico del calendario migratorio
#' (E6.5, migración interautonómica en España, 2000).
#'
#' Para intervalos de `n` años y una cohorte ficticia `S_1 = l0`:
#' `m = Mx / nPx`, probabilidad acumulada de migrar en el intervalo para
#' quien aún no ha migrado `n_ec = n * m / (1 + (n/2) * m)`, migrantes
#' teóricos `nMx = Sx * n_ec` y supervivientes sin migrar
#' \eqn{S_{x+n} = S_x - nM_x}. La **intensidad migratoria** (porcentaje de la
#' cohorte que migraría alguna vez bajo los patrones observados) es
#' `100 * sum(nMx) / l0` (equivalente a `sum(nMx) / (l0 / 100)`, y a
#' `sum(nMx) / 1000` con la cohorte habitual `l0 = 100000`) y la
#' **edad media a la migración** es
#' `sum((edades + n/2) * nMx) / sum(nMx)`.
#'
#' @param nPx Vector numérico con la población en cada grupo de edad.
#' @param Mx Vector numérico con los migrantes observados en cada grupo de
#'   edad (misma longitud que `nPx`).
#' @param n Amplitud del grupo de edad en años (escalar positivo; 5 por
#'   defecto para grupos quinquenales).
#' @param l0 Tamaño de la cohorte ficticia inicial (escalar positivo;
#'   100000 por defecto).
#' @param edades Vector numérico opcional con la edad inicial de cada
#'   grupo; por defecto `seq(0, by = n, length.out = length(nPx))`.
#' @param grafico Lógico: si `TRUE` se añade un objeto ggplot2 con el
#'   calendario (`n_ec` frente a la edad media del grupo).
#'
#' @return Lista con `tabla` (data.frame con `grupo`, `edad`, `nPx`,
#'   `Mx`, `m`, `n_ec`, `Sx` y `nMx`), `intensidad` (en porcentaje),
#'   `edad_media` (en años) y, si `grafico = TRUE`, `grafico`.
#'
#' @examples
#' #Espana 2000 (E6.5), tres primeros grupos quinquenales
#' nP <- c(1920886, 1903923, 2100711)
#' M <- c(17938, 22747, 18538)
#' r <- DemBas_tabla_migracion_abreviada(nP, M)
#' r$tabla
#' r$intensidad
#' r$edad_media
#'
#' @export
DemBas_tabla_migracion_abreviada <- function(nPx, Mx, n = 5, l0 = 100000,
                                             edades = NULL,
                                             grafico = FALSE) {
  if (!is.numeric(nPx) || !is.numeric(Mx) || anyNA(nPx) || anyNA(Mx))
    stop("nPx y Mx deben ser vectores numericos sin NA")
  if (length(nPx) != length(Mx) || length(nPx) < 1L)
    stop("nPx y Mx deben tener la misma longitud")
  if (any(nPx <= 0) || any(Mx < 0))
    stop("nPx debe ser positivo y Mx no negativo")
  if (!is.numeric(n) || length(n) != 1L || !is.finite(n) || n <= 0)
    stop("`n` debe ser un numero positivo")
  if (!is.numeric(l0) || length(l0) != 1L || !is.finite(l0) || l0 <= 0)
    stop("`l0` debe ser un numero positivo")
  if (!is.logical(grafico) || length(grafico) != 1L || is.na(grafico))
    stop("`grafico` debe ser TRUE o FALSE")
  k <- length(nPx)
  if (is.null(edades)) {
    edades <- seq(0, by = n, length.out = k)
  } else {
    if (!is.numeric(edades) || length(edades) != k || anyNA(edades))
      stop("`edades` debe ser un vector numerico de la misma longitud que nPx")
    if (any(diff(edades) <= 0))
      stop("`edades` debe estar en orden creciente")
  }
  m <- Mx / nPx
  n_ec <- n * m / (1 + (n / 2) * m)
  Sx <- nMx <- numeric(k)
  Sx[1] <- l0
  for (j in seq_len(k)) {
    nMx[j] <- Sx[j] * n_ec[j]
    if (j < k) Sx[j + 1] <- Sx[j] - nMx[j]
  }
  intensidad <- 100 * sum(nMx) / l0
  edad_media <- sum((edades + n / 2) * nMx) / sum(nMx)
  tabla <- data.frame(
    grupo = paste0(edades, "-", edades + n - 1),
    edad = edades,
    nPx = nPx,
    Mx = Mx,
    m = m,
    n_ec = n_ec,
    Sx = Sx,
    nMx = nMx,
    row.names = NULL, stringsAsFactors = FALSE)
  salida <- list(tabla = tabla,
                 intensidad = intensidad,
                 edad_media = edad_media)
  if (grafico) {
    if (!requireNamespace("ggplot2", quietly = TRUE))
      stop("Se necesita el paquete ggplot2 para `grafico = TRUE`")
    salida$grafico <-
      ggplot2::ggplot(tabla,
                      ggplot2::aes(x = edad + n / 2, y = n_ec)) +
      ggplot2::geom_line(linewidth = 0.9) +
      ggplot2::geom_point(size = 2) +
      ggplot2::labs(x = "Edad",
                    y = "Probabilidad de migrar en el intervalo",
                    title = "Calendario de migraci\u00f3n") +
      ggplot2::theme_minimal()
  }
  salida
}
