#
# CRECIMIENTO DE LA POBLACION ------
#
# Descomposicion del crecimiento, ecuacion compensatoria, tasas de
# crecimiento, tiempo de duplicacion y modelos de proyeccion (Tema 8).


#' @title Descomposición del crecimiento poblacional
#'
#' @description Descompone el crecimiento total de una población en
#'   crecimiento natural (`CN = N - D`) y saldo migratorio
#'   (`SM = I - E`), de modo que `CT = CN + SM`. Admite series anuales
#'   (un valor por período) o escalares, y añade una fila `Total` con
#'   las sumas de todas las columnas numéricas cuando se proporciona
#'   `anios` o hay más de un período.
#'
#'   **Atención:** esta función no debe confundirse con
#'   [DemBas_decomposicion_arriaga()], que descompone la diferencia de
#'   esperanza de vida entre dos tablas de vida por grupos de edad.
#'
#' @param N Vector numérico (o escalar) con los nacimientos de cada período.
#' @param D Vector numérico (o escalar) con las defunciones de cada período.
#' @param I Vector numérico (o escalar) con los inmigrantes de cada período.
#' @param E Vector numérico (o escalar) con los emigrantes de cada período.
#' @param anios Vector opcional con las etiquetas de los períodos (por
#'   ejemplo, `2000:2003`). Debe tener longitud 1 o la misma longitud que
#'   los flujos. Si se suministra, se añade la fila `Total` incluso cuando
#'   solo hay un período. Si es `NULL`, se numeran los períodos de `1` a `n`.
#'
#' @return `data.frame` con columnas `anio`, `N`, `D`, `I`, `E`, `CN`, `SM`
#'   y `CT`, más una última fila `anio = "Total"` cuando hay más de un
#'   período o se da `anios`.
#'
#' @examples
#' # Ejercicio E8.1 (apuntes Tema 8): período 2000-2004
#' DemBas_descomposicion_crecimiento(
#'   N = c(33069, 34901, 37853, 41198),
#'   D = c(36509, 36724, 37316, 37760),
#'   I = c(3750, 9018, 14346, 20084),
#'   E = c(4650, 2819, 1663, 908),
#'   anios = 2000:2003)
#'
#' @export
DemBas_descomposicion_crecimiento <- function(N, D, I, E, anios = NULL) {
  flujos <- list(N = N, D = D, I = I, E = E)
  for (nm in names(flujos)) {
    if (!is.numeric(flujos[[nm]]) || any(!is.finite(flujos[[nm]])))
      stop("`", nm, "` debe ser un vector num\u00e9rico finito")
  }
  lens <- vapply(flujos, length, integer(1))
  n <- max(lens)
  if (n == 0L)
    stop("Los flujos de entrada no pueden estar vac\u00edos")
  if (any(lens != 1L & lens != n))
    stop("N, D, I y E deben tener la misma longitud o ser escalares")
  if (!is.null(anios)) {
    if (!is.numeric(anios) || any(!is.finite(anios)) ||
        (length(anios) != 1L && length(anios) != n))
      stop("`anios` debe ser num\u00e9rico finito de longitud 1 o igual al n\u00famero de per\u00edodos")
  }

  N <- rep(as.numeric(N), length.out = n)
  D <- rep(as.numeric(D), length.out = n)
  I <- rep(as.numeric(I), length.out = n)
  E <- rep(as.numeric(E), length.out = n)
  CN <- N - D
  SM <- I - E
  CT <- CN + SM

  etiqueta <- if (is.null(anios)) as.character(seq_len(n)) else as.character(anios)
  res <- data.frame(
    anio = etiqueta, N = N, D = D, I = I, E = E,
    CN = CN, SM = SM, CT = CT, stringsAsFactors = FALSE)

  if (!is.null(anios) || n > 1L) {
    total <- data.frame(
      anio = "Total", N = sum(N), D = sum(D), I = sum(I), E = sum(E),
      CN = sum(CN), SM = sum(SM), CT = sum(CT), stringsAsFactors = FALSE)
    res <- rbind(res, total)
    rownames(res) <- NULL
  }
  res
}


#' @title Ecuación compensatoria de la población
#'
#' @description Calcula la población estimada a partir de una población
#'   inicial y sus componentes (ecuación de equilibrio o compensatoria):
#'   `P_calculada = P0 + N - D + I - E`, o bien
#'   `P_calculada = P0 + N - D + SM` si se facilita directamente el saldo
#'   migratorio `SM`.
#'
#'   Si se proporciona `P_censo`, devuelve además el contraste censal
#'   `contraste = P_censo - P_calculada` (negativo cuando el censo registra
#'   menos población de la estimada) y la tasa de subenumeración, en
#'   porcentaje, `(P_calculada - P_censo) / P_calculada * 100`.
#'
#' @param P0 Población inicial (escalar numérico positivo o no negativo).
#' @param N Nacimientos del período (escalar numérico, por defecto `0`).
#' @param D Defunciones del período (escalar numérico, por defecto `0`).
#' @param I Inmigrantes del período. No se puede combinar con `SM`.
#' @param E Emigrantes del período. No se puede combinar con `SM`.
#' @param SM Saldo migratorio del período (`I - E`). Alternativa a `I`/`E`;
#'   si se da, se ignoran `I` y `E` (de hecho, no pueden suministrarse).
#' @param P_censo Población censal observada al final del período, para
#'   contrastar la estimación. Si es `NULL`, `contraste` y
#'   `subenumeracion_pct` valen `NA_real_`.
#'
#' @return Lista con `P_calculada`, `contraste` y `subenumeracion_pct`.
#'
#' @examples
#' # Ejercicio E8.2 (apuntes Tema 8): contraste del censo de 1984
#' DemBas_ecuacion_compensatoria(
#'   P0 = 1902093, N = 663910, D = 96018, SM = 50000, P_censo = 2389939)
#'
#' @export
DemBas_ecuacion_compensatoria <- function(P0, N = 0, D = 0, I = NULL,
                                          E = NULL, SM = NULL, P_censo = NULL) {
  escalares <- list(P0 = P0, N = N, D = D, SM = SM, P_censo = P_censo)
  for (nm in names(escalares)) {
    x <- escalares[[nm]]
    if (!is.null(x) && (!is.numeric(x) || length(x) != 1L || !is.finite(x)))
      stop("`", nm, "` debe ser un escalar num\u00e9rico finito")
  }
  for (nm in c("I", "E")) {
    x <- get(nm)
    if (!is.null(x) && (!is.numeric(x) || length(x) != 1L || !is.finite(x)))
      stop("`", nm, "` debe ser un escalar num\u00e9rico finito")
  }
  if (P0 < 0)
    stop("`P0` debe ser no negativo")
  if (!is.null(SM) && (!is.null(I) || !is.null(E)))
    stop("No se puede combinar `SM` con `I` o `E`")

  sm <- if (!is.null(SM)) {
    SM
  } else {
    (if (is.null(I)) 0 else I) - (if (is.null(E)) 0 else E)
  }
  P_calc <- P0 + N - D + sm

  contraste <- NA_real_
  subenumeracion_pct <- NA_real_
  if (!is.null(P_censo)) {
    contraste <- P_censo - P_calc
    if (P_calc == 0)
      stop("No se puede calcular la subenumeraci\u00f3n si `P_calculada` es 0")
    subenumeracion_pct <- (P_calc - P_censo) / P_calc * 100
  }
  list(P_calculada = P_calc, contraste = contraste,
       subenumeracion_pct = subenumeracion_pct)
}


#' @title Tasa de crecimiento poblacional (inversa de los modelos)
#'
#' @description Inversa de los modelos de crecimiento: dada la población
#'   inicial `P0`, la final `P1` y el número de años `n`, calcula la tasa
#'   anual de crecimiento según el modelo elegido:
#'   \describe{
#'     \item{`"aditivo"`}{`(P1 - P0) / (P0 * n)` (crecimiento lineal).}
#'     \item{`"geometrico"`}{`(P1 / P0)^(1 / n) - 1` (crecimiento compuesto anual).}
#'     \item{`"exponencial"`}{`log(P1 / P0) / n` (crecimiento continuo).}
#'   }
#'   Es vectorial en `P1` y `P0` (con reciclado de longitud 1).
#'
#' @param P1 Vector numérico con la población final (positiva).
#' @param P0 Vector numérico con la población inicial (positiva).
#' @param n Número positivo de años transcurridos (escalar).
#' @param metodo Modelo de crecimiento: `"geometrico"` (defecto),
#'   `"exponencial"` o `"aditivo"`.
#'
#' @return Vector numérico con la tasa anual de crecimiento (tanto por uno).
#'
#' @examples
#' # Ejercicio E8.2: tasas exactas 1984-2000
#' DemBas_tasa_crecimiento(3810179, 2416809, n = 16.07, metodo = "aditivo")
#' DemBas_tasa_crecimiento(3810179, 2416809, n = 16.07, metodo = "geometrico")
#' DemBas_tasa_crecimiento(3810179, 2416809, n = 16.07, metodo = "exponencial")
#'
#' @export
DemBas_tasa_crecimiento <- function(P1, P0, n = 1,
                                    metodo = c("geometrico", "exponencial", "aditivo")) {
  metodo <- match.arg(metodo)
  if (!is.numeric(n) || length(n) != 1L || !is.finite(n) || n <= 0)
    stop("`n` debe ser un escalar num\u00e9rico finito positivo")
  if (!is.numeric(P1) || !is.numeric(P0) || length(P1) == 0L || length(P0) == 0L)
    stop("`P1` y `P0` deben ser vectores num\u00e9ricos no vac\u00edos")
  if (any(!is.finite(P1)) || any(!is.finite(P0)) ||
      any(P1 <= 0) || any(P0 <= 0))
    stop("`P1` y `P0` deben ser finitos y estrictamente positivos")
  if (length(P1) != length(P0) && length(P1) != 1L && length(P0) != 1L)
    stop("`P1` y `P0` deben tener la misma longitud o uno de ellos ser escalar")

  switch(metodo,
    aditivo = (P1 - P0) / (P0 * n),
    geometrico = (P1 / P0)^(1 / n) - 1,
    exponencial = log(P1 / P0) / n)
}


#' @title Tiempo de duplicación de la población
#'
#' @description Número de años necesarios para que una población se
#'   duplique a una tasa anual constante `r`, según el modelo:
#'   \describe{
#'     \item{`"exponencial"`}{`log(2) / r` (de `2 = exp(r * n)`).}
#'     \item{`"geometrico"`}{`log(2) / log(1 + r)` (de `2 = (1 + r)^n`).}
#'     \item{`"aditivo"`}{`1 / r` (de `2 = 1 + r * n`).}
#'   }
#'   Vectorial en `r`.
#'
#' @param r Vector numérico con la tasa anual de crecimiento; todos sus
#'   valores deben ser estrictamente positivos (lo que garantiza
#'   `1 + r > 0`).
#' @param metodo Modelo de crecimiento: `"exponencial"` (defecto),
#'   `"geometrico"` o `"aditivo"`.
#'
#' @return Vector numérico con los años hasta duplicar la población.
#'
#' @examples
#' # Ejercicio E8.2: tiempos de duplicación con las tasas del cuadro
#' DemBas_tiempo_duplicacion(0.036, metodo = "aditivo")
#' DemBas_tiempo_duplicacion(0.029, metodo = "geometrico")
#' DemBas_tiempo_duplicacion(0.028, metodo = "exponencial")
#'
#' @export
DemBas_tiempo_duplicacion <- function(r, metodo = c("exponencial", "geometrico", "aditivo")) {
  metodo <- match.arg(metodo)
  if (!is.numeric(r) || length(r) == 0L || any(!is.finite(r)) || any(r <= 0))
    stop("`r` debe ser un vector num\u00e9rico finito con valores estrictamente positivos")
  if (1 + min(r) <= 0)
    stop("Se requiere `1 + r > 0`")

  switch(metodo,
    exponencial = log(2) / r,
    geometrico = log(2) / log(1 + r),
    aditivo = 1 / r)
}


#' @title Proyección con tasas brutas constantes
#'
#' @description Proyecta la población aplicando una tasa neta anual
#'   constante derivada de la tasa bruta de natalidad (`TBN`), la tasa
#'   bruta de mortalidad (`TBM`) y la tasa bruta de migración neta (`sm`):
#'   `r = (TBN - TBM + sm) / 1000` cuando `por_mil = TRUE` (tasas en tantos
#'   por mil), o `r = TBN - TBM + sm` cuando `por_mil = FALSE` (tanto por uno).
#'   \describe{
#'     \item{`base = "anual"`}{`P(t+1) = P(t) * (1 + r)`, aplicando las
#'       tasas sobre la población de cada año (equivalente al modelo
#'       geométrico).}
#'     \item{`base = "inicial"`}{`P(t) = P0 * (1 + r)^t`, referida siempre
#'       a la población inicial.}
#'   }
#'   La fila `ano = 0` contiene `P0` y las filas `1:anos` las proyecciones.
#'   La columna `tasa` repite la tasa neta de crecimiento anual en la misma
#'   escala que las entradas (por mil si `por_mil = TRUE`, tanto por uno en
#'   caso contrario).
#'
#' @param P0 Población inicial (escalar numérico positivo).
#' @param TBN Tasa bruta de natalidad anual (escalar numérico).
#' @param TBM Tasa bruta de mortalidad anual (escalar numérico).
#' @param sm Tasa bruta de migración neta anual (escalar numérico).
#' @param anos Número entero no negativo de años a proyectar.
#' @param base Base de aplicación de las tasas: `"anual"` (defecto) o
#'   `"inicial"`.
#' @param por_mil Lógico: si `TRUE` (defecto), `TBN`, `TBM` y `sm` se
#'   interpretan en tantos por mil y se dividen entre 1000.
#'
#' @return `data.frame` con columnas `ano` (`0:anos`), `poblacion` y `tasa`.
#'
#' @examples
#' # Ejercicio E8.1: tasas brutas de 2003 sobre P(1-1-2004)
#' DemBas_proyeccion_tasas_brutas(
#'   P0 = 4134192, TBN = 10.0200, TBM = 9.1838, sm = 4.6639, anos = 5)
#'
#' @export
DemBas_proyeccion_tasas_brutas <- function(P0, TBN = 0, TBM = 0, sm = 0,
                                           anos = 5, base = c("anual", "inicial"),
                                           por_mil = TRUE) {
  base <- match.arg(base)
  escalares <- list(P0 = P0, TBN = TBN, TBM = TBM, sm = sm, anos = anos)
  for (nm in names(escalares)) {
    x <- escalares[[nm]]
    if (!is.numeric(x) || length(x) != 1L || !is.finite(x))
      stop("`", nm, "` debe ser un escalar num\u00e9rico finito")
  }
  if (!is.logical(por_mil) || length(por_mil) != 1L || is.na(por_mil))
    stop("`por_mil` debe ser TRUE o FALSE")
  if (P0 <= 0)
    stop("`P0` debe ser estrictamente positivo")
  if (anos < 0 || anos != floor(anos))
    stop("`anos` debe ser un entero no negativo")

  tasa_neta <- TBN - TBM + sm
  r <- tasa_neta / if (por_mil) 1000 else 1
  if (1 + r <= 0)
    stop("La tasa neta de crecimiento no puede ser inferior o igual al 100 % negativo")

  t <- seq.int(0, anos)
  poblacion <- if (base == "anual") {
    out <- numeric(length(t))
    out[1L] <- P0
    if (anos > 0L) {
      for (i in seq_len(anos)) out[i + 1L] <- out[i] * (1 + r)
    }
    out
  } else {
    P0 * (1 + r)^t
  }
  data.frame(ano = t, poblacion = poblacion,
             tasa = rep(tasa_neta, length(t)))
}


#' @title Proyección de la población según modelos de crecimiento
#'
#' @description Proyecta la población a `tiempo` años desde el origen
#'   (`t = 0`, con población `P0`) mediante uno de los modelos clásicos:
#'   \describe{
#'     \item{`"aritmetico"`}{`P(t) = P0 * (1 + r * t)` (crecimiento lineal).}
#'     \item{`"geometrico"`}{`P(t) = P0 * (1 + r)^t` (crecimiento compuesto).}
#'     \item{`"exponencial"`}{`P(t) = P0 * exp(r * t)` (crecimiento continuo).}
#'     \item{`"logistico"`}{`P(t) = K / (1 + exp(-r * (t - t0)) * (K / P0 - 1))`,
#'       con `K > P0`. Esta parametrización satisface `P(t0) = P0` (por
#'       tanto `P(0) = P0` con el `t0 = 0` por defecto), tiene asíntota
#'       superior `K` cuando `t` crece (si `r > 0`) y asíntota inferior 0
#'       hacia el pasado. El punto de inflexión se alcanza en
#'       `t = t0 + log(K / P0 - 1) / r`; en particular, con `P0 = K / 2`
#'       y `t0 = 0` se obtiene la forma habitual
#'       `P(t) = K / (1 + exp(-r * t))`, cuyo punto de inflexión es `t = 0`
#'       (p. ej. `P(1990) = K / 2` si `t` se mide desde 1990). Un `t0`
#'       distinto de 0 desplaza horizontalmente la curva, de modo que la
#'       población igual a `P0` se alcanza en `t = t0` en lugar de `t = 0`.}
#'   }
#'
#'   Si `tiempo` es `NULL`, se proyecta sobre `0:anos` y se devuelve un
#'   `data.frame` con columnas `tiempo` y `poblacion`. Si `tiempo` es un
#'   escalar, se devuelve **un único valor numérico**; si es un vector de
#'   longitud mayor que 1, se devuelve un `data.frame` con una fila por
#'   tiempo. Con `tiempo = 0` (y `t0 = 0` en el modelo logístico) el
#'   resultado es `P0`. Los argumentos `K` y `t0` solo se usan con
#'   `metodo = "logistico"`.
#'
#' @param P0 Población en el origen `t = 0` (escalar numérico positivo).
#' @param r Tasa anual de crecimiento (escalar numérico finito).
#' @param anos Horizonte de proyección en años, usado solo cuando
#'   `tiempo = NULL` (`tiempo = 0:anos`). Debe ser entero no negativo.
#' @param metodo Modelo de crecimiento: `"aritmetico"` (defecto),
#'   `"geometrico"`, `"exponencial"` o `"logistico"`.
#' @param K Umbral máximo de población (capacidad de carga), obligatorio
#'   y estrictamente mayor que `P0` cuando `metodo = "logistico"`.
#' @param t0 Tiempo en el que el modelo logístico alcanza `P0` (escalar
#'   numérico finito, por defecto `0`). Ver detalles.
#' @param tiempo Vector opcional de tiempos (años desde el origen) a los
#'   que se evalúa la proyección. Si es escalar, el valor devuelto es
#'   numérico; si es `NULL`, se usa `seq.int(0, anos)`.
#'
#' @return Valor numérico si `tiempo` es escalar; en caso contrario,
#'   `data.frame` con columnas `tiempo` y `poblacion`.
#'
#' @examples
#' # Ejercicio E8.1: proyección a 2009 desde 2004 (t = 5) con r = 0,00550008
#' r2003 <- 4134192 / 4111578 - 1
#' DemBas_proyecta_modelos(4134192, r2003, tiempo = 5, metodo = "aritmetico")
#' DemBas_proyecta_modelos(4134192, r2003, tiempo = 5, metodo = "geometrico")
#' DemBas_proyecta_modelos(4134192, r2003, tiempo = 5, metodo = "exponencial")
#' # Logístico: P(1990) = 4.000.000 = K/2, 19 años hasta 2009
#' DemBas_proyecta_modelos(4e6, r2003, metodo = "logistico", K = 8e6, tiempo = 19)
#'
#' @export
DemBas_proyecta_modelos <- function(P0, r, anos = 5,
                                    metodo = c("aritmetico", "geometrico",
                                               "exponencial", "logistico"),
                                    K = NULL, t0 = 0, tiempo = NULL) {
  metodo <- match.arg(metodo)
  for (nm in c("P0", "r", "anos", "t0")) {
    x <- get(nm)
    if (!is.numeric(x) || length(x) != 1L || !is.finite(x))
      stop("`", nm, "` debe ser un escalar num\u00e9rico finito")
  }
  if (P0 <= 0)
    stop("`P0` debe ser estrictamente positivo")
  if (anos < 0 || anos != floor(anos))
    stop("`anos` debe ser un entero no negativo")
  if (metodo == "logistico") {
    if (is.null(K) || !is.numeric(K) || length(K) != 1L ||
        !is.finite(K) || K <= P0)
      stop("`K` debe ser un escalar num\u00e9rico finito mayor que `P0` para el modelo log\u00edstico")
  }
  if (!is.null(tiempo)) {
    if (!is.numeric(tiempo) || length(tiempo) == 0L || any(!is.finite(tiempo)))
      stop("`tiempo` debe ser un vector num\u00e9rico finito no vac\u00edo")
    if (any(tiempo < 0))
      stop("`tiempo` debe contener valores no negativos")
  }

  t <- if (is.null(tiempo)) seq.int(0, anos) else as.numeric(tiempo)
  poblacion <- switch(metodo,
    aritmetico = {
      if (any(1 + r * t <= 0))
        stop("El modelo aritm\u00e9tico produce poblaci\u00f3n no positiva para los tiempos solicitados")
      P0 * (1 + r * t)
    },
    geometrico = {
      if (1 + r <= 0)
        stop("El modelo geom\u00e9trico requiere `1 + r > 0`")
      P0 * (1 + r)^t
    },
    exponencial = P0 * exp(r * t),
    logistico = K / (1 + exp(-r * (t - t0)) * (K / P0 - 1))
  )

  if (!is.null(tiempo) && length(tiempo) == 1L)
    return(as.numeric(poblacion))
  data.frame(tiempo = t, poblacion = as.numeric(poblacion))
}
