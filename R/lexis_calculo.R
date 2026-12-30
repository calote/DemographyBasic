#
# CALCULO A PARTIR DEL DIAGRAMA DE LEXIS ------
#

## Balance de cohortes, tasas en celdas y triangulos, clasificacion de
## observaciones y cocientes, edad censal/padronal y variacion del grupo 65+.
## Complementa a R/lexis.R (dibujo) sin anadir dependencias nuevas.


#' @title Balance de una cohorte a lo largo de pasos sucesivos
#'
#' @description
#' Aplica la ecuacion de balance de una generacion a lo largo de una sucesion
#' de pasos (celdas o intervalos del diagrama de Lexis), partiendo de un stock
#' inicial `S_0` en `(anio0, edad0)`:
#'
#' \deqn{S_k = S_0 - \sum_{j=1}^{k} salidas_j + \sum_{j=1}^{k} entradas_j}
#'
#' Cada paso avanza una unidad de calendario y una unidad de edad sobre la
#' diagonal de la cohorte, de modo que la generacion se mantiene constante:
#' `anio_nacimiento = anio0 - edad0 - 1` (regla de 1 de enero: Calendario -
#' Duracion - 1). El paso 0 reproduce el stock inicial.
#'
#' Es el procedimiento de los ejercicios E2.1 y E2.3 de los apuntes: la
#' generacion 1976, con 30.000 efectivos de 25 anos cumplidos a 1-1-2002 y
#' salidas por emigracion 600, 750, 900, 1.000, 1.200 y 800, queda con 24.750
#' de 28 anos cumplidos a 1-1-2005, y 27.750 al llegar a la edad exacta de
#' 27 anos (tras las tres primeras salidas).
#'
#' @param stock0 Numerico escalar: efectivo inicial de la cohorte (stock).
#' @param anio0 Numerico escalar: ano del stock inicial (calendario).
#' @param edad0 Numerico escalar: edad cumplida de la cohorte en `anio0`.
#' @param salidas Vector numerico de flujos de salida, ordenados por paso
#'   (uno por celda o intervalo); todos deben ser finitos y no negativos.
#' @param entradas Vector numerico de flujos de entrada, de la misma longitud
#'   que `salidas` o un escalar que se recicla. `NULL` equivale a ceros
#'   (poblacion cerrada, sin inmigracion).
#' @param allow_negative Logico escalar: si `FALSE` (por defecto) la funcion
#'   detiene con un error cuando algun stock es negativo; si `TRUE` permite
#'   stocks negativos emitiendo una advertencia (util para diagnosticar
#'   flujos incoherentes).
#'
#' @return Data.frame con una fila por paso (0 a `length(salidas)`) y columnas
#'   `paso`, `anio`, `edad`, `stock` y `anio_nacimiento`.
#'
#' @examples
#' ## E2.3: generacion 1976, sin mortalidad ni inmigracion
#' bal <- DemBas_balance_cohorte(
#'   stock0 = 30000, anio0 = 2002, edad0 = 25,
#'   salidas = c(600, 750, 900, 1000, 1200, 800))
#' bal$stock[c(1, 4, 7)]
#' bal$anio_nacimiento[1]
#'
#' @export
DemBas_balance_cohorte <- function(stock0, anio0, edad0, salidas,
                                   entradas = NULL, allow_negative = FALSE) {
  escalar <- function(x, nm) {
    if (!is.numeric(x) || length(x) != 1L || !is.finite(x))
      stop("`", nm, "` debe ser un unico numero finito.")
  }
  escalar(stock0, "stock0")
  escalar(anio0, "anio0")
  escalar(edad0, "edad0")
  if (!is.numeric(salidas) || length(salidas) < 1L || any(!is.finite(salidas)))
    stop("`salidas` debe ser un vector numerico no vacio de valores finitos.")
  if (any(salidas < 0))
    stop("`salidas` no puede contener valores negativos.")
  n <- length(salidas)
  if (is.null(entradas)) {
    entradas <- rep(0, n)
  } else if (!is.numeric(entradas) || any(!is.finite(entradas))) {
    stop("`entradas` debe ser numerico y finito.")
  } else if (length(entradas) == 1L) {
    entradas <- rep(entradas, n)
  } else if (length(entradas) != n) {
    stop("`entradas` debe tener la misma longitud que `salidas` (o ser un escalar).")
  }
  if (any(entradas < 0))
    stop("`entradas` no puede contener valores negativos.")
  if (!is.logical(allow_negative) || length(allow_negative) != 1L ||
      is.na(allow_negative))
    stop("`allow_negative` debe ser TRUE o FALSE.")
  if (!allow_negative && stock0 < 0)
    stop("`stock0` no puede ser negativo (usa allow_negative = TRUE para permitirlo).")

  paso <- 0L:n
  stock <- stock0 - c(0, cumsum(salidas)) + c(0, cumsum(entradas))
  neg <- stock < 0
  if (any(neg)) {
    msg <- paste0("El balance produce stocks negativos en los pasos ",
                  paste(paso[neg], collapse = ", "), ".")
    if (!allow_negative)
      stop(msg, " Usa allow_negative = TRUE para permitirlos.")
    warning(msg)
  }
  data.frame(
    paso = paso,
    anio = anio0 + paso,
    edad = edad0 + paso,
    stock = stock,
    anio_nacimiento = rep(anio0 - edad0 - 1, length(paso))
  )
}


#' @title Tasas y probabilidades en las celdas del diagrama de Lexis
#'
#' @description
#' Para cada celda `(anio, edad)` del Lexis calcula las defunciones totales
#' sumando los dos triangulos separados por la diagonal de cohorte, la
#' poblacion media entre las dos fechas y las tasas y probabilidades
#' derivadas:
#'
#' \deqn{D = def_{sup\_izq} + def_{inf\_der}, \quad
#'       \bar{P} = (P_{inicio} + P_{fin})/2}
#'
#' \deqn{m = f \cdot D/\bar{P}, \quad q = \frac{2 m_u}{2 + m_u}, \quad p = 1 - q}
#'
#' donde `f = 1000` si `por_mil = TRUE` y `f = 1` en caso contrario, y
#' `m_u = D / P_media` es la tasa en tanto por uno (imprescindible para
#' aplicar la relacion de Chiodo `q = 2m/(2 + m)` aunque `m` se devuelva en
#' tantos por mil). Corresponde al ejercicio E3.7 de los apuntes: para la
#' celda `(80, 1999)` con `5950 + 5471` defunciones y poblaciones `191862` y
#' `191364`, se obtiene `m = 59,6045` ‰, `q = 0,057880` y `p = 0,942120`.
#'
#' @param datos Data.frame con una fila por celda y columnas `anio`, `edad`,
#'   `def_sup_izq`, `def_inf_der`, `pob_inicio` y `pob_fin` (defunciones en
#'   los dos triangulos y stocks a inicio y fin del ano, a la misma edad
#'   cumplida). Las columnas numericas deben ser finitas y no negativas, con
#'   `pob_inicio + pob_fin > 0`.
#' @param por_mil Logico escalar: si `TRUE` (por defecto), `m` se expresa en
#'   tantos por mil (‰); si `FALSE`, en tanto por uno.
#'
#' @return Tibble con las columnas de `datos` mas `D`, `P_media`, `m`, `q` y
#'   `p` (probabilidad de morir y de sobrevivir en el intervalo de edad).
#'
#' @examples
#' ## E3.7 (celda edad 80, ano 1999)
#' d <- data.frame(anio = 1999, edad = 80,
#'                 def_sup_izq = 5950, def_inf_der = 5471,
#'                 pob_inicio = 191862, pob_fin = 191364)
#' DemBas_tasas_lexis(d)
#' DemBas_tasas_lexis(d, por_mil = FALSE)
#'
#' @export
DemBas_tasas_lexis <- function(datos, por_mil = TRUE) {
  if (!is.data.frame(datos))
    stop("`datos` debe ser un data.frame.")
  nec <- c("anio", "edad", "def_sup_izq", "def_inf_der",
           "pob_inicio", "pob_fin")
  if (!all(nec %in% names(datos)))
    stop("`datos` debe tener columnas: ", paste(nec, collapse = ", "))
  if (!is.logical(por_mil) || length(por_mil) != 1L || is.na(por_mil))
    stop("`por_mil` debe ser TRUE o FALSE.")
  for (v in nec[-c(1, 2)]) {
    x <- datos[[v]]
    if (!is.numeric(x) || any(!is.finite(x)))
      stop("La columna `", v, "` debe ser numerica y finita.")
    if (any(x < 0))
      stop("La columna `", v, "` no puede contener valores negativos.")
  }
  D <- datos$def_sup_izq + datos$def_inf_der
  P_media <- (datos$pob_inicio + datos$pob_fin) / 2
  if (any(P_media <= 0))
    stop("`pob_inicio + pob_fin` debe ser positivo en cada fila.")
  m_unit <- D / P_media
  m <- (if (por_mil) 1000 else 1) * m_unit
  q <- 2 * m_unit / (2 + m_unit)
  p <- 1 - q
  tibble::tibble(
    anio = datos$anio,
    edad = datos$edad,
    def_sup_izq = datos$def_sup_izq,
    def_inf_der = datos$def_inf_der,
    pob_inicio = datos$pob_inicio,
    pob_fin = datos$pob_fin,
    D = D,
    P_media = P_media,
    m = m,
    q = q,
    p = p
  )
}


#' @title Tasa especifica de fecundidad (o mortalidad) a partir de los dos triangulos del Lexis
#'
#' @description
#' Calcula tasas especificas por 1.000 a partir de los dos triangulos de la
#' celda o banda del diagrama de Lexis. La diferencia esencial entre los dos
#' tipos de observacion esta en el **denominador**:
#'
#' \itemize{
#'   \item `"periodo_edad"` (observacion transversal, celda periodo x edad
#'     cumplida): el numerador suma los dos triangulos de la misma celda
#'     `(t, x)` —`vNac_x_c1 + vNac_x_c2`— y el denominador promedia los
#'     stocks de la **misma edad x** a 1-1-t y a 1-1-(t+1), `P_x_t1` y
#'     `P_x2_t2` (poblacion a la misma edad x en ambas fechas). Formula:
#'     \deqn{(vNac_{x}^{c1} + vNac_{x}^{c2}) /
#'           \left[\frac{P_x(t_1) + P_x(t_2)}{2}\right] \cdot 1000}
#'   \item `"cohorte_periodo"` (observacion de una generacion a lo largo del
#'     ano t): el numerador suma todos los sucesos de esa cohorte en el ano,
#'     `sum(vNac_c_t) = sum(vNac_x_c1) + sum(vNac_x_c2)`, y el denominador
#'     promedia los stocks de la **misma cohorte con edades desplazadas** en
#'     las dos fechas: `P_x_t1` (edad x a 1-1-t) y `P_x2_t2` (edad x+1 a
#'     1-1-(t+1)). Formula:
#'     \deqn{\frac{\sum vNac_c^t}
#'           {\left[\frac{\sum P_x(t_1) + \sum P_{x+1}(t_2)}{2}\right]} \cdot 1000}
#' }
#'
#' En `periodo_edad` los cuatro argumentos pueden ser vectores de la misma
#' longitud (una tasa por celda/grupo), reciclando escalares; en
#' `cohorte_periodo` los numeradores se suman y `P_x_t1` y `P_x2_t2` deben
#' tener longitudes iguales o ser ambos escalares. `amplitud` permite escalar
#' el resultado cuando se agrupan `amplitud` edades o anos elementales en un
#' unico cociente (suma de tasas especificas, base del indice sintetico); con
#' `amplitud = 1` (por defecto) se aplican literalmente las formulas anteriores.
#'
#' Ejemplos de los apuntes (E4.2): `periodo_edad` de 26 anos en 2002 =
#' `(9056 + 8723) / mean(c(355700, 366760)) * 1000 = 49,21795` ‰;
#' cohorte-periodo de la G1970 en 2002 =
#' `(16974 + 17587) / mean(c(343393, 352267)) * 1000 = 99,36176` ‰.
#'
#' @param vNac_x_c1 Vector numerico: sucesos del primer triangulo de la celda
#'   (generacion que aun no ha cumplido la edad x al inicio del ano,
#'   `cohorte = anio - edad - 1`).
#' @param vNac_x_c2 Vector numerico: sucesos del segundo triangulo de la celda
#'   (generacion que ya cumplio la edad x al inicio del ano,
#'   `cohorte = anio - edad`).
#' @param P_x_t1 Vector numerico: poblacion (stock) a la fecha inicial `t1`.
#'   En `periodo_edad`, a edad x; en `cohorte_periodo`, a la edad de la
#'   cohorte en `t1`.
#' @param P_x2_t2 Vector numerico: poblacion (stock) a la fecha final `t2`.
#'   En `periodo_edad`, a la **misma edad x**; en `cohorte_periodo`, a la
#'   edad desplazada de la cohorte en `t2`.
#' @param tipo `"periodo_edad"` (por defecto) o `"cohorte_periodo"`; se
#'   admite coincidencia parcial.
#' @param amplitud Numerico escalar positivo: factor de escala para tasas
#'   agregadas sobre varias edades o periodos unitarios (1 = tasa especifica
#'   simple por 1.000).
#'
#' @return Vector numerico con la tasa (o tasas) en tantos por mil.
#'
#' @examples
#' ## E4.2 d) TEF periodo-edad de 26 anos en 2002
#' DemBas_tasa_especifica_lexis(9056, 8723, 355700, 366760,
#'                              tipo = "periodo_edad")
#' ## E4.2 e) TEF cohorte-periodo de la generacion 1970 en 2002
#' DemBas_tasa_especifica_lexis(16974, 17587, 343393, 352267,
#'                              tipo = "cohorte_periodo")
#'
#' @export
DemBas_tasa_especifica_lexis <- function(vNac_x_c1, vNac_x_c2,
                                         P_x_t1, P_x2_t2,
                                         tipo = c("periodo_edad",
                                                  "cohorte_periodo"),
                                         amplitud = 1) {
  tipo <- match.arg(tipo)
  if (!is.numeric(amplitud) || length(amplitud) != 1L ||
      !is.finite(amplitud) || amplitud <= 0)
    stop("`amplitud` debe ser un numero positivo.")
  args <- list(vNac_x_c1 = vNac_x_c1, vNac_x_c2 = vNac_x_c2,
               P_x_t1 = P_x_t1, P_x2_t2 = P_x2_t2)
  for (nm in names(args)) {
    x <- args[[nm]]
    if (!is.numeric(x) || length(x) < 1L || any(!is.finite(x)))
      stop("`", nm, "` debe ser un vector numerico no vacio de valores finitos.")
    if (any(x < 0))
      stop("`", nm, "` no puede contener valores negativos.")
  }
  recicla <- function(a, b, na, nb) {
    la <- length(a); lb <- length(b)
    if (la == lb) return(list(a, b))
    if (la == 1L) return(list(rep(a, lb), b))
    if (lb == 1L) return(list(a, rep(b, la)))
    stop("Longitudes incompatibles entre `", na, "` (", la, ") y `", nb,
         "` (", lb, ").")
  }
  if (tipo == "periodo_edad") {
    num_ab <- recicla(vNac_x_c1, vNac_x_c2, "vNac_x_c1", "vNac_x_c2")
    pob_ab <- recicla(P_x_t1, P_x2_t2, "P_x_t1", "P_x2_t2")
    num <- num_ab[[1]] + num_ab[[2]]
    P_media <- (pob_ab[[1]] + pob_ab[[2]]) / 2
    if (any(P_media <= 0))
      stop("La media de las poblaciones debe ser positiva.")
    comp <- recicla(num, P_media, "vNac_x_c1 + vNac_x_c2",
                    "media(P_x_t1, P_x2_t2)")
    return(comp[[1]] / comp[[2]] * 1000 * amplitud)
  }
  lp1 <- length(P_x_t1); lp2 <- length(P_x2_t2)
  if (lp1 != lp2 && !(lp1 == 1L && lp2 == 1L))
    stop("En `cohorte_periodo`, `P_x_t1` y `P_x2_t2` deben tener la misma ",
         "longitud o ser ambos escalares.")
  num <- sum(vNac_x_c1) + sum(vNac_x_c2)
  P_media <- (sum(P_x_t1) + sum(P_x2_t2)) / 2
  if (P_media <= 0)
    stop("La media de las poblaciones de la cohorte debe ser positiva.")
  num / P_media * 1000 * amplitud
}


#' Es una funcion auxiliar interna: comprueba si una dimension del Lexis esta presente
#'
#' @param x Vector, escalar o `NULL`.
#' @return Logico de la misma longitud que `x` (`FALSE` para `NULL`, `NA`,
#'   o `FALSE` logico).
#' @keywords internal
.DemBas_es_presente <- function(x) {
  if (is.null(x)) return(FALSE)
  if (is.logical(x)) return(!is.na(x) & x)
  !is.na(x)
}


#' @title Clasificacion geometrica de una observacion del diagrama de Lexis
#'
#' @description
#' Clasifica cada observacion segun dos criterios:
#'
#' \itemize{
#'   \item `tipo`: `"stock"` (efectivo en un instante: punto o segmento
#'     vertical sobre la linea de contemporaneos, cuando se da `fecha`) o
#'     `"flujo"` (sucesos a lo largo de un intervalo: segmento horizontal,
#'     rectangulo, triangulo o paralelogramo).
#'   \item `orientacion`: `"transversal"` (lectura periodo-edad, analisis de
#'     periodo), `"longitudinal"` (lectura cohorte-edad, seguimiento de una
#'     generacion) o `"cohorte-periodo"` (una generacion a lo largo de un
#'     periodo).
#'   \item `geometria`: descripcion de la forma correspondiente.
#' }
#'
#' Reglas de decision (una dimension se considera presente si su argumento no
#' es `NULL`, `NA` ni `FALSE`; valores logicalos `TRUE`/`FALSE` tambien son
#' admitidos como indicadores de presencia/ausencia):
#'
#' \tabular{lll}{
#'   `fecha` presente (o ninguna dimension) \tab stock \tab transversal;
#'   punto o segmento vertical segun haya `edad` \cr
#'   `periodo` + `edad`, sin `cohorte` \tab flujo \tab transversal;
#'   rectangulo (celda periodo x edad) \cr
#'   `cohorte` + `edad`, sin `periodo` \tab flujo \tab longitudinal;
#'   paralelogramo (banda de cohorte x edad) \cr
#'   `cohorte` + `periodo`, sin `edad` \tab flujo \tab cohorte-periodo;
#'   paralelogramo (banda de cohorte x periodo) \cr
#'   las tres dimensiones \tab flujo \tab longitudinal; triangulo dentro de
#'   la celda (requiere estadistica con generacion) \cr
#'   solo `edad` (o `edad_punto = TRUE`) \tab flujo \tab transversal;
#'   segmento horizontal sobre la linea de aniversario (flujo a edad exacta) \cr
#'   solo `cohorte` \tab flujo \tab longitudinal; segmento diagonal \cr
#'   solo `periodo` \tab flujo \tab transversal; segmento horizontal de periodo
#' }
#'
#' Acepta escalares o vectores en los cuatro argumentos (los escalares se
#' reciclan; longitudes distintas mayores que 1 producen un error). Con
#' `formato = "data.frame"` devuelve una tabla con `tipo`, `orientacion`,
#' `geometria` y `dimensiones`; con `formato = "etiqueta"`, un vector de
#' etiquetas `"<tipo> / <orientacion>"`.
#'
#' Se aplica a los ejercicios E2.1, E2.2 y E2.3 de los apuntes (stocks a
#' 1-1-2004 y 1-1-2005 frente a flujos por celda, triangulo, paralelogramo y
#' edad exacta).
#'
#' @param periodo Valor, vector o logico que identifica la dimension periodo
#'   (p. ej. `2002`); `NULL`/`NA`/`FALSE` si la observacion no la especifica.
#' @param edad Valor, vector o logico que identifica la dimension edad (p. ej.
#'   `75`); `NULL`/`NA`/`FALSE` si no aparece.
#' @param cohorte Valor, vector o logico que identifica la generacion (ano de
#'   nacimiento); `NULL`/`NA`/`FALSE` si no aparece.
#' @param fecha Fecha (o vector de fechas) de referencia de un stock, o
#'   `TRUE`/`FALSE` como indicador. Si no es `NULL` y no es `NA`/`FALSE`, la
#'   observacion se clasifica como `"stock"`.
#' @param edad_punto Logico escalar o vector: si `TRUE` para una observacion de
#'   tipo `"flujo"`, la edad se refiere a una edad **exacta** (linea horizontal
#'   de aniversario, como los 27.750 llegados a los 27 anos en E2.3) y no a un
#'   intervalo de edad cumplida.
#' @param formato `"data.frame"` (por defecto) o `"etiqueta"`.
#'
#' @return Data.frame con `tipo`, `orientacion`, `geometria` y `dimensiones`
#'   (una fila por observacion), o vector de etiquetas si
#'   `formato = "etiqueta"`.
#'
#' @examples
#' ## E2.1: flujo periodo-edad, triangulo de cohorte y stock en fecha
#' DemBas_tipo_observacion(periodo = 2001, edad = 75)
#' DemBas_tipo_observacion(periodo = 2002, edad = 75, cohorte = 1927)
#' DemBas_tipo_observacion(periodo = NULL, edad = 0,
#'                         fecha = as.Date("2004-01-01"))
#' DemBas_tipo_observacion(c(2001, 2001, NA), c(75, 75, 75),
#'                         c(NA, 1926, NA), formato = "etiqueta")
#'
#' @export
DemBas_tipo_observacion <- function(periodo, edad, cohorte = NULL,
                                    fecha = NULL, edad_punto = FALSE,
                                    formato = c("data.frame", "etiqueta")) {
  formato <- match.arg(formato)
  longitudes <- vapply(list(periodo, edad, cohorte, fecha, edad_punto),
                       function(x) if (is.null(x)) 0L else length(x), integer(1))
  n <- max(c(1L, longitudes[longitudes > 0L]))
  expande <- function(x, nm) {
    if (is.null(x)) return(rep(FALSE, n))
    v <- if (is.logical(x)) !is.na(x) & x else !is.na(x)
    if (length(v) == 1L) return(rep(v, n))
    if (length(v) != n)
      stop("Longitudes incompatibles en `", nm, "` (", length(v),
           " frente a ", n, ").")
    v
  }
  p <- expande(periodo, "periodo")
  e <- expande(edad, "edad")
  co <- expande(cohorte, "cohorte")
  f <- expande(fecha, "fecha")
  ep <- expande(edad_punto, "edad_punto")

  tipo <- ifelse(f, "stock", "flujo")
  tipo[!p & !e & !co & !f] <- "stock"

  orientacion <- character(n)
  geometria <- character(n)
  dimensiones <- character(n)
  for (i in seq_len(n)) {
    dims <- c(if (p[i]) "periodo", if (e[i]) "edad",
              if (co[i]) "cohorte", if (f[i]) "fecha")
    dimensiones[i] <- paste(dims, collapse = ", ")
    if (tipo[i] == "stock") {
      orientacion[i] <- "transversal"
      geometria[i] <- if (e[i])
        "segmento vertical sobre la linea de contemporaneos (stock por edad en una fecha)"
      else "punto (stock en un instante)"
    } else if (p[i] && e[i] && co[i]) {
      orientacion[i] <- "longitudinal"
      geometria[i] <- if (ep[i])
        "segmento horizontal a edad exacta de una cohorte"
      else
        "triangulo dentro de la celda (tres dimensiones: periodo, edad y cohorte)"
    } else if (p[i] && e[i]) {
      orientacion[i] <- "transversal"
      geometria[i] <- if (ep[i])
        "segmento horizontal sobre la linea de aniversario (flujo a edad exacta)"
      else "rectangulo (cuadrado periodo x edad cumplida)"
    } else if (co[i] && e[i]) {
      orientacion[i] <- "longitudinal"
      geometria[i] <- "paralelogramo (banda de cohorte x edad cumplida)"
    } else if (co[i] && p[i]) {
      orientacion[i] <- "cohorte-periodo"
      geometria[i] <- "paralelogramo (banda de cohorte x periodo)"
    } else if (e[i]) {
      orientacion[i] <- "transversal"
      geometria[i] <- "segmento horizontal sobre la linea de aniversario (flujo a edad exacta)"
    } else if (co[i]) {
      orientacion[i] <- "longitudinal"
      geometria[i] <- "segmento diagonal (linea de vida de la cohorte)"
    } else {
      orientacion[i] <- "transversal"
      geometria[i] <- "segmento horizontal de periodo (flujo a lo largo del ano)"
    }
  }
  if (formato == "etiqueta") return(paste0(tipo, " / ", orientacion))
  data.frame(tipo = tipo, orientacion = orientacion,
             geometria = geometria, dimensiones = dimensiones,
             stringsAsFactors = FALSE)
}


#' @title Clasificacion de cocientes demograficos: proporcion, razon, tasa y probabilidad
#'
#' @description
#' Aplica la tipologia clasica de los cocientes demograficos (E2.4 de los
#' apuntes) segun la naturaleza de numerador y denominador, si el numerador
#' esta incluido en el denominador y si el cociente tiene dimension temporal:
#'
#' \tabular{lll}{
#'   `num_tipo` \tab `den_tipo`, `incluido`, `temporal` \tab resultado \cr
#'   `"flujo"` \tab `"semipoblacion"` (o `"poblacion_media"`), `temporal = TRUE`
#'     \tab `"Tasa"` (flujo / poblacion media; p. ej. TBN) \cr
#'   `"flujo"` \tab `"poblacion_expuesta"`, `"stock"` o `"flujo"` con
#'     `incluido = TRUE`, `temporal = TRUE` \tab `"Probabilidad"`
#'     (supervivientes de una generacion / efectivo inicial expuesto) \cr
#'   `"stock"` \tab `"stock"` con `incluido = TRUE`, `temporal = FALSE`
#'     \tab `"Proporcion"` (p. ej. 15-30 anos / poblacion total, en \%) \cr
#'   resto \tab — \tab `"Razon"` (numerador no incluido o sin dimension
#'     temporal; p. ej. 15-30 anos / 65 y mas anos) \cr
#' }
#'
#' Los cuatro argumentos aceptan escalares o vectores reciclables y devuelven
#' un vector de caracteres de la misma longitud. Las etiquetas con acento se
#' escriben con acentos en la documentacion, mientras que en el codigo R se
#' generan mediante escapes Unicode para mantener `R CMD check` limpio.
#'
#' @param num_tipo `"flujo"` o `"stock"`: naturaleza del numerador.
#' @param den_tipo `"stock"`, `"semipoblacion"` (alias `"poblacion_media"`),
#'   `"poblacion_expuesta"` o `"flujo"`: naturaleza del denominador.
#' @param incluido Logico: si el numerador esta incluido en el denominador
#'   (mismo conjunto o misma generacion expuesta al riesgo).
#' @param temporal Logico: si el cociente lleva dimension temporal (requerido
#'   para `"Tasa"` y `"Probabilidad"`).
#'
#' @return Vector de caracteres con `"Proporción"`, `"Razón"`, `"Tasa"` o
#'   `"Probabilidad"`.
#'
#' @examples
#' ## E2.4: los cuatro tipos de cociente
#' DemBas_tipo_cociente("flujo", "semipoblacion", incluido = FALSE, temporal = TRUE)
#' DemBas_tipo_cociente("stock", "stock", incluido = TRUE, temporal = FALSE)
#' DemBas_tipo_cociente("stock", "stock", incluido = FALSE, temporal = FALSE)
#' DemBas_tipo_cociente("flujo", "poblacion_expuesta", incluido = TRUE, temporal = TRUE)
#'
#' @export
DemBas_tipo_cociente <- function(num_tipo, den_tipo,
                                 incluido = TRUE, temporal = TRUE) {
  num_ok <- c("flujo", "stock")
  den_ok <- c("stock", "semipoblacion", "poblacion_media",
              "poblacion_expuesta", "flujo")
  if (!is.character(num_tipo) || any(!num_tipo %in% num_ok))
    stop("`num_tipo` debe ser \"flujo\" o \"stock\".")
  if (!is.character(den_tipo) || any(!den_tipo %in% den_ok))
    stop("`den_tipo` debe ser uno de: ", paste(den_ok, collapse = ", "))
  if (!is.logical(incluido) || any(is.na(incluido)))
    stop("`incluido` debe ser logico sin NA.")
  if (!is.logical(temporal) || any(is.na(temporal)))
    stop("`temporal` debe ser logico sin NA.")
  n <- max(length(num_tipo), length(den_tipo),
           length(incluido), length(temporal))
  rec <- function(x) if (length(x) == 1L) rep(x, n) else x
  num <- rec(num_tipo); den <- rec(den_tipo)
  inc <- rec(incluido); tmp <- rec(temporal)
  den[den == "poblacion_media"] <- "semipoblacion"

  res <- rep(NA_character_, n)
  res[num == "flujo" & den == "semipoblacion" & tmp] <- "Tasa"
  es_prob <- is.na(res) & num == "flujo" & inc & tmp &
    den %in% c("poblacion_expuesta", "stock", "flujo")
  res[es_prob] <- "Probabilidad"
  es_prop <- is.na(res) & !tmp & inc & num == "stock" & den == "stock"
  res[es_prop] <- "Proporci\u00f3n"
  res[is.na(res)] <- "Raz\u00f3n"
  res
}


#' @title Edad censal, edad padronal y edad exacta a partir de la cohorte y la fecha
#'
#' @description
#' Calcula la edad segun las dos reglas clasicas de registro (E7.1 de los
#' apuntes) y la edad exacta en la fecha de referencia:
#'
#' \itemize{
#'   \item `"censal"`: edad cumplida **durante el ano natural**,
#'     `edad_cumplida = anio - cohorte`, independientemente de que el
#'     aniversario caiga antes o despues de la fecha censal.
#'   \item `"padron"`: anos **cumplidos en la fecha de referencia** (1 de
#'     enero por defecto),
#'     `edad_cumplida = anio - cohorte - as.integer(aniversario > fecha)`.
#'   \item `edad_exacta`: anos cumplidos en `fecha` mas la fraccion de ano
#'     transcurrida desde el ultimo cumpleanos,
#'     `anos_cumplidos_en_fecha + dias_desde_ultimo_cumpleanos / 365.2425`.
#' }
#'
#' Para los nacidos el 4-4-1972 (E7.1): en el Censo de 2001 (1-11-2001)
#' `edad_cumplida = 29` y `edad_exacta = 29 + 211/365.2425 = 29,5777` anos;
#' en el Padron de 2002 (1-1-2002) `edad_cumplida = 29` y
#' `edad_exacta = 29 + 272/365.2425 = 29,7447` anos.
#'
#' @param cohorte Ano de nacimiento (numerico, escalar o vector).
#' @param anio Ano de referencia del censo o del padron (numerico).
#' @param mes Mes de nacimiento (1 a 12, por defecto 1).
#' @param dia Dia de nacimiento (1 a 31, por defecto 1).
#' @param tipo `"censal"` (por defecto) o `"padron"`; se admite coincidencia
#'   parcial.
#' @param fecha Fecha de referencia (`Date` o cadena `"AAAA-MM-DD"`). Por
#'   defecto es el 1 de enero de `anio` (fecha padronal); para conocer la edad
#'   exacta en la fecha censal se debe pasar explicitamente (p. ej.
#'   `as.Date("2001-11-01")`).
#' @param formato `"data.frame"` (por defecto) o `"lista"`.
#'
#' @return Data.frame (o lista si `formato = "lista"`) con `edad_cumplida`,
#'   `edad_exacta`, `aniversario` y las columnas de contexto `cohorte`,
#'   `anio`, `fecha` y `tipo`, una fila por observacion.
#'
#' @examples
#' ## E7.1: nacidos el 4-4-1972
#' DemBas_edad_fecha(1972, 2001, 4, 4, tipo = "censal",
#'                   fecha = as.Date("2001-11-01"))
#' DemBas_edad_fecha(1972, 2002, 4, 4, tipo = "padron")
#'
#' @export
DemBas_edad_fecha <- function(cohorte, anio, mes = 1, dia = 1,
                              tipo = c("censal", "padron"),
                              fecha = NULL,
                              formato = c("data.frame", "lista")) {
  tipo <- match.arg(tipo)
  formato <- match.arg(formato)
  args <- list(cohorte = cohorte, anio = anio, mes = mes, dia = dia)
  for (nm in names(args)) {
    x <- args[[nm]]
    if (!is.numeric(x) || length(x) < 1L || any(!is.finite(x)))
      stop("`", nm, "` debe ser numerico y finito.")
  }
  n <- max(lengths(args))
  rec <- function(x, nm) {
    if (length(x) == 1L) return(rep(x, n))
    if (length(x) != n)
      stop("Longitudes incompatibles en `", nm, "` (", length(x),
           " frente a ", n, ").")
    x
  }
  cohorte <- rec(cohorte, "cohorte")
  anio <- rec(anio, "anio")
  mes <- rec(mes, "mes")
  dia <- rec(dia, "dia")
  if (any(mes < 1 | mes > 12)) stop("`mes` debe estar entre 1 y 12.")
  if (any(dia < 1 | dia > 31)) stop("`dia` debe estar entre 1 y 31.")

  if (is.null(fecha)) {
    fecha_ref <- as.Date(sprintf("%d-01-01", as.integer(anio)),
                         format = "%Y-%m-%d")
  } else {
    if (is.character(fecha)) fecha <- as.Date(fecha, format = "%Y-%m-%d")
    if (!inherits(fecha, "Date") || any(is.na(fecha)))
      stop("`fecha` debe ser un objeto Date o una cadena 'AAAA-MM-DD' valida.")
    if (length(fecha) == 1L) fecha <- rep(fecha, n)
    if (length(fecha) != n)
      stop("`fecha` debe tener longitud 1 o la misma longitud que `anio`.")
    fecha_ref <- fecha
  }

  aniversario <- as.Date(sprintf("%d-%02d-%02d", as.integer(anio),
                                 as.integer(mes), as.integer(dia)),
                         format = "%Y-%m-%d")
  bisiesto <- function(a) (a %% 4 == 0 & a %% 100 != 0) | (a %% 400 == 0)
  f29 <- is.na(aniversario) & mes == 2 & dia == 29 & !bisiesto(anio)
  if (any(f29))
    aniversario[f29] <- as.Date(sprintf("%d-02-28", as.integer(anio[f29])),
                                format = "%Y-%m-%d")
  if (any(is.na(aniversario)))
    stop("`mes` y `dia` no forman una fecha de nacimiento valida.")

  anios_cumplidos <- anio - cohorte - as.integer(aniversario > fecha_ref)
  edad_cumplida <- if (tipo == "censal") anio - cohorte else anios_cumplidos

  ultimo_cumple <- aniversario
  post <- aniversario > fecha_ref
  if (any(post)) {
    anio_ant <- as.integer(anio[post]) - 1L
    m_post <- as.integer(mes[post]); d_post <- as.integer(dia[post])
    prev <- as.Date(sprintf("%d-%02d-%02d", anio_ant, m_post, d_post),
                    format = "%Y-%m-%d")
    f29_ant <- is.na(prev) & m_post == 2 & d_post == 29 & !bisiesto(anio_ant)
    if (any(f29_ant))
      prev[f29_ant] <- as.Date(sprintf("%d-02-28", anio_ant[f29_ant]),
                               format = "%Y-%m-%d")
    ultimo_cumple[post] <- prev
  }
  dias <- as.numeric(fecha_ref - ultimo_cumple)
  if (any(dias < 0))
    stop("`fecha` es anterior al ultimo cumpleanos de la cohorte.")
  edad_exacta <- anios_cumplidos + dias / 365.2425

  salida <- list(
    cohorte = cohorte, anio = anio, fecha = fecha_ref,
    aniversario = aniversario, edad_cumplida = edad_cumplida,
    edad_exacta = edad_exacta, tipo = rep(tipo, n)
  )
  if (formato == "lista") return(salida)
  as.data.frame(salida, stringsAsFactors = FALSE)
}


#' @title Variacion del grupo de 65 y mas anos por entrada de cohorte
#'
#' @description
#' Proyecta el stock de 65 y mas anos de un ano al siguiente segun la
#' ecuacion de balance del ejercicio E7.3 de los apuntes:
#'
#' \deqn{P_{65+}^{t+1} = P_{64}^{t} + P_{65+}^{t}
#'       - d_{t,t+1}^{64+} + SM_{t,t+1}^{64+}}
#'
#' donde `entradas_65` es P64(t) (los que cumplen 65 anos durante el ano t),
#' `p65mas` es P65+(t), `defunciones` son d(t, t+1) del grupo 64+ y
#' `saldo_mig` es SM(t, t+1) del grupo 64+. Si no se facilitan defunciones ni saldo
#' migratorio se toman como cero. La cohorte entrante a 1 de enero de `anio`
#' es `cohorte_65 = anio - 65 - 1` (1932 en 1998, ..., 1939 en 2005): el
#' desplome de las generaciones 1937-1939, nacidas durante la Guerra Civil,
#' explica la desaceleracion del crecimiento de los 65+ a partir de 2003.
#'
#' @param anios Vector numerico de anos iniciales `t` de cada intervalo
#'   `(t, t+1)`.
#' @param p65mas Vector numerico de la misma longitud: P65+(t) a 1 de
#'   enero de cada `anio` (no negativo).
#' @param entradas_65 Vector numerico de la misma longitud: P64(t),
#'   efectivo de la cohorte que entra en 65+ durante el ano `t` (no negativo).
#' @param defunciones Vector numerico opcional: defunciones de 64 y mas anos
#'   en `(t, t+1)`; `NULL` o escalar se reciclan a cero o al valor dado.
#' @param saldo_mig Vector numerico opcional: saldo migratorio del grupo 64+ en
#'   `(t, t+1)`; `NULL` equivale a cero y admite valores negativos.
#'
#' @return Data.frame con `anio`, `poblacion_esperada` (P65+(t+1)),
#'   `crecimiento` (`poblacion_esperada - p65mas`) y `cohorte_65`
#'   (`anio - 65 - 1`).
#'
#' @examples
#' ## E7.3: primer intervalo, con defunciones ajustadas para cuadrar el padron
#' DemBas_variacion_grupo_65mas(1998:2000,
#'   p65mas = c(6503770, 6739561, 6842142),
#'   entradas_65 = c(437983, 442653, 424920),
#'   defunciones = c(202192, 340072, 229509))
#'
#' @export
DemBas_variacion_grupo_65mas <- function(anios, p65mas, entradas_65,
                                         defunciones = NULL,
                                         saldo_mig = NULL) {
  oblig <- list(anios = anios, p65mas = p65mas, entradas_65 = entradas_65)
  for (nm in names(oblig)) {
    x <- oblig[[nm]]
    if (!is.numeric(x) || length(x) < 1L || any(!is.finite(x)))
      stop("`", nm, "` debe ser un vector numerico no vacio de valores finitos.")
  }
  n <- length(anios)
  if (length(p65mas) != n || length(entradas_65) != n)
    stop("`anios`, `p65mas` y `entradas_65` deben tener la misma longitud.")
  if (any(p65mas < 0)) stop("`p65mas` no puede contener valores negativos.")
  if (any(entradas_65 < 0))
    stop("`entradas_65` no puede contener valores negativos.")
  rec <- function(x, nm, defecto = 0) {
    if (is.null(x)) return(rep(defecto, n))
    if (!is.numeric(x) || any(!is.finite(x)))
      stop("`", nm, "` debe ser numerico y finito.")
    if (length(x) == 1L) return(rep(x, n))
    if (length(x) != n)
      stop("`", nm, "` debe tener longitud 1 o ", n, ".")
    x
  }
  def <- rec(defunciones, "defunciones")
  sm <- rec(saldo_mig, "saldo_mig")
  if (any(def < 0)) stop("`defunciones` no puede contener valores negativos.")
  esperada <- entradas_65 + p65mas - def + sm
  data.frame(
    anio = anios,
    poblacion_esperada = esperada,
    crecimiento = esperada - p65mas,
    cohorte_65 = anios - 65 - 1
  )
}
