# Utilidades demograficas transversales ----
#
# Procedimientos sueltos de los apuntes que no forman una familia completa:
# mortalidad infantil, sobremortalidad masculina, cruce de tasas, edad mediana
# por grupos, cociente de localizacion, tipologia de ramas y apoyo a tablas
# de vida (E3.1, E3.2, E3.3, E3.4, E3.6, E7.6, E7.7 y E7.8).

.DemBas_ud_misma_longitud <- function(x, y, nx, ny) {
  if (length(x) != length(y)) {
    stop(sprintf(
      "`%s` (longitud %d) y `%s` (longitud %d) deben tener la misma longitud",
      nx, length(x), ny, length(y)
    ), call. = FALSE)
  }
  invisible(TRUE)
}

.DemBas_ud_no_na <- function(x, nombre) {
  if (anyNA(x)) {
    stop(sprintf("`%s` no debe contener valores NA", nombre), call. = FALSE)
  }
  invisible(TRUE)
}

.DemBas_ud_columna <- function(tabla, candidatos) {
  encontrada <- intersect(candidatos, names(tabla))
  if (length(encontrada) == 0L) {
    stop(sprintf(
      "La tabla debe contener alguna columna entre: %s",
      paste(candidatos, collapse = ", ")
    ), call. = FALSE)
  }
  encontrada[1]
}

# 1. Tasas de mortalidad infantil -------------------------------------------------

#' Tasas de mortalidad neonatal, posneonatal, infantil y bruta
#'
#' Calcula los componentes de la mortalidad infantil con sus denominadores
#' correctos (nacidos vivos del mismo periodo) y, opcionalmente, la tasa bruta
#' de mortalidad sobre la poblacion media. Admite escalares o series de varios
#' periodos.
#'
#' @details Las tres primeras tasas utilizan `Nacimientos` como denominador:
#' \describe{
#'   \item{Neonatal}{\eqn{1000 \cdot D_{<1\,mes} / Nacimientos}}
#'   \item{Posneonatal}{\eqn{1000 \cdot (D_{<1\,anio} - D_{<1\,mes}) / Nacimientos}}
#'   \item{Infantil}{\eqn{1000 \cdot D_{<1\,anio} / Nacimientos}}
#' }
#'La tasa `Total` (bruta de mortalidad) solo se calcula si se facilitan a la vez
#'`Def_totales` y `PobMedia`: \eqn{1000 \cdot Def_{totales} / PobMedia}.
#'Con `por_mil = FALSE` se devuelven las mismas tasas en tanto por uno.
#'
#' @param Nacimientos Numero (o vector) de nacidos vivos del periodo. Debe ser
#'   finito y positivo.
#' @param Def_menos_1_mes Defunciones ocurridas antes de cumplir un mes.
#' @param Def_menos_1_anio Defunciones ocurridas antes de cumplir un ano; debe
#'   ser mayor o igual que `Def_menos_1_mes`.
#' @param Def_totales Total de defunciones del periodo (opcional; requiere
#'   `PobMedia`).
#' @param PobMedia Poblacion media del periodo (opcional; requiere
#'   `Def_totales` y debe ser positiva).
#' @param por_mil Logico. Si `TRUE` (por defecto), las tasas se expresan por
#'   cada 1000 (por mil); si `FALSE`, en tanto por uno.
#'
#' @return Tibble de una fila por periodo con columnas `Neonatal`,
#'   `Posneonatal`, `Infantil` y, cuando se aportan los totales, `Total`.
#'
#' @examples
#' DemBas_tasas_mortalidad_infantil(410583, 772, 1120, 410611, 46564570)
#' DemBas_tasas_mortalidad_infantil(410583, 772, 1120, por_mil = FALSE)
#'
#' @export
DemBas_tasas_mortalidad_infantil <- function(Nacimientos, Def_menos_1_mes,
                                             Def_menos_1_anio,
                                             Def_totales = NULL,
                                             PobMedia = NULL,
                                             por_mil = TRUE) {
  .DemBas_check_numerico(Nacimientos, "Nacimientos")
  .DemBas_check_numerico(Def_menos_1_mes, "Def_menos_1_mes")
  .DemBas_check_numerico(Def_menos_1_anio, "Def_menos_1_anio")
  .DemBas_ud_no_na(Nacimientos, "Nacimientos")
  .DemBas_ud_no_na(Def_menos_1_mes, "Def_menos_1_mes")
  .DemBas_ud_no_na(Def_menos_1_anio, "Def_menos_1_anio")
  .DemBas_ud_misma_longitud(Nacimientos, Def_menos_1_mes,
                            "Nacimientos", "Def_menos_1_mes")
  .DemBas_ud_misma_longitud(Nacimientos, Def_menos_1_anio,
                            "Nacimientos", "Def_menos_1_anio")
  if (any(!is.finite(Nacimientos)) || any(Nacimientos <= 0)) {
    stop("`Nacimientos` debe ser finito y positivo", call. = FALSE)
  }
  if (any(Def_menos_1_mes < 0) || any(Def_menos_1_anio < 0)) {
    stop("Las defunciones no pueden ser negativas", call. = FALSE)
  }
  if (any(Def_menos_1_anio < Def_menos_1_mes)) {
    stop("`Def_menos_1_anio` no puede ser menor que `Def_menos_1_mes`",
         call. = FALSE)
  }
  if (!is.logical(por_mil) || length(por_mil) != 1L || is.na(por_mil)) {
    stop("`por_mil` debe ser TRUE o FALSE", call. = FALSE)
  }
  escala <- if (por_mil) 1000 else 1

  res <- tibble::tibble(
    Neonatal = escala * Def_menos_1_mes / Nacimientos,
    Posneonatal = escala * (Def_menos_1_anio - Def_menos_1_mes) / Nacimientos,
    Infantil = escala * Def_menos_1_anio / Nacimientos
  )

  if (is.null(Def_totales) != is.null(PobMedia)) {
    stop("`Def_totales` y `PobMedia` deben facilitarse conjuntamente",
         call. = FALSE)
  }
  if (!is.null(Def_totales)) {
    .DemBas_check_numerico(Def_totales, "Def_totales")
    .DemBas_check_numerico(PobMedia, "PobMedia")
    .DemBas_ud_no_na(Def_totales, "Def_totales")
    .DemBas_ud_no_na(PobMedia, "PobMedia")
    .DemBas_ud_misma_longitud(Nacimientos, Def_totales,
                              "Nacimientos", "Def_totales")
    .DemBas_ud_misma_longitud(Nacimientos, PobMedia,
                              "Nacimientos", "PobMedia")
    if (any(Def_totales < 0) || any(!is.finite(PobMedia)) || any(PobMedia <= 0)) {
      stop("`Def_totales` debe ser no negativo y `PobMedia` finito y positivo",
           call. = FALSE)
    }
    res$Total <- escala * Def_totales / PobMedia
  }
  res
}

# 2. Sobremortalidad masculina ---------------------------------------------------

#' Cociente de sobremortalidad masculina
#'
#' Cociente por edad entre la tasa especifica de mortalidad de los hombres y la
#' de las mujeres, \eqn{SM_x = m_x^H / m_x^M}. Un valor superior a 1 indica
#' mayor mortalidad masculina; valores inferiores a 1 indican ventaja masculina.
#'
#' @details El resultado es adimensional (por defecto) y se devuelve sin nombres.
#' El argumento `por_mil` se mantiene por homogeneidad con el resto del paquete:
#' cuando es `TRUE` el cociente se multiplica por 100, expresandose como
#' porcentaje respecto a la mortalidad femenina (no por 1000).
#'
#' @param mx_h Vector numerico con las tasas de mortalidad masculinas por edad,
#'   en tanto por uno o en por mil (misma escala que `mx_m`).
#' @param mx_m Vector numerico con las tasas de mortalidad femeninas por edad,
#'   estrictamente positivas y de la misma longitud que `mx_h`.
#' @param por_mil Logico. Si `TRUE`, devuelve `100 * mx_h / mx_m`; si `FALSE`
#'   (por defecto), `mx_h / mx_m`.
#'
#' @return Vector numerico sin nombres con el cociente de sobremortalidad en
#'   cada edad.
#'
#' @examples
#' DemBas_sobremortalidad(c(0.00315, 0.00025), c(0.00270, 0.00020))
#' DemBas_sobremortalidad(c(0.00315, 0.00025), c(0.00270, 0.00020),
#'                        por_mil = TRUE)
#'
#' @export
DemBas_sobremortalidad <- function(mx_h, mx_m, por_mil = FALSE) {
  .DemBas_check_numerico(mx_h, "mx_h")
  .DemBas_check_numerico(mx_m, "mx_m")
  .DemBas_ud_misma_longitud(mx_h, mx_m, "mx_h", "mx_m")
  .DemBas_ud_no_na(mx_h, "mx_h")
  .DemBas_ud_no_na(mx_m, "mx_m")
  if (any(mx_h < 0) || any(!is.finite(mx_h))) {
    stop("`mx_h` debe ser finito y no negativo", call. = FALSE)
  }
  if (any(mx_m <= 0) || any(!is.finite(mx_m))) {
    stop("`mx_m` debe ser finito y estrictamente positivo", call. = FALSE)
  }
  if (!is.logical(por_mil) || length(por_mil) != 1L || is.na(por_mil)) {
    stop("`por_mil` debe ser TRUE o FALSE", call. = FALSE)
  }
  escala <- if (por_mil) 100 else 1
  unname(escala * mx_h / mx_m)
}

# 3. Primera edad que supera un umbral -------------------------------------------

#' Primera edad en que una tasa supera un umbral
#'
#' Localiza la primera edad `>= desde` en la que la tasa `mx` excede
#' estrictamente `umbral`, ignorando los valores `NA`. Util, por ejemplo, para
#' encontrar la primera edad adulta cuya tasa de mortalidad supera la de la
#' edad 0.
#'
#' @param edades Vector numerico con las edades (o marcas de edad) asociadas a
#'   `mx`.
#' @param mx Vector numerico con las tasas, de la misma longitud que `edades`.
#' @param umbral Numero finito que debe ser superado (`mx > umbral`).
#' @param desde Edad minima a partir de la cual se busca el cruce. Por defecto
#'   0.
#'
#' @return La menor edad que cumple `edades >= desde` y `mx > umbral`, o
#'   `NA_real_` si no se supera el umbral.
#'
#' @examples
#' mx <- c(9.12, 0.85, 0.50, 9.74)
#' DemBas_cruce_tasa(0:3, mx, umbral = 9.12, desde = 1)
#' DemBas_cruce_tasa(0:3, mx, umbral = 50)
#'
#' @export
DemBas_cruce_tasa <- function(edades, mx, umbral, desde = 0) {
  .DemBas_check_numerico(edades, "edades")
  .DemBas_check_numerico(mx, "mx")
  .DemBas_check_escalar(umbral, "umbral")
  .DemBas_check_escalar(desde, "desde")
  .DemBas_ud_misma_longitud(edades, mx, "edades", "mx")
  sel <- !is.na(edades) & !is.na(mx) & edades >= desde & mx > umbral
  if (!any(sel)) return(NA_real_)
  as.numeric(min(edades[sel]))
}

# 4. Edad mediana a partir de grupos de edad -------------------------------------

#' Edad mediana de la poblacion agrupada por intervalos
#'
#' Calcula la edad mediana por interpolacion lineal dentro del grupo que
#' contiene la mitad de la poblacion acumulada, a partir de los limites
#' inferiores de cada grupo y su amplitud comun.
#'
#' @details Se determina \eqn{i = \min\{k: \sum_{j \le k} P_j \ge P/2\}} y se
#' interpolan \eqn{x_i + \frac{P/2 - \sum_{j < i} P_j}{P_i}\,n}. Si la mitad
#' cae en el primer grupo, la poblacion previa se toma como 0.
#'
#' @param limites_inf Vector numerico con los limites inferiores de los grupos,
#'   en orden creciente.
#' @param poblacion Vector numerico no negativo con la poblacion de cada grupo,
#'   de la misma longitud que `limites_inf`; la suma debe ser positiva.
#' @param amplitud Numero positivo con la amplitud de cada grupo (5 para grupos
#'   quinquenales).
#'
#' @return Un numero: la edad mediana estimada.
#'
#' @examples
#' DemBas_edad_mediana_grupos(c(0, 5, 10), c(100, 300, 100), amplitud = 5)
#' DemBas_edad_mediana_grupos(c(0, 5), c(30, 70), amplitud = 5)
#'
#' @export
DemBas_edad_mediana_grupos <- function(limites_inf, poblacion, amplitud = 5) {
  .DemBas_check_numerico(limites_inf, "limites_inf")
  .DemBas_check_numerico(poblacion, "poblacion")
  .DemBas_check_escalar(amplitud, "amplitud")
  .DemBas_ud_misma_longitud(limites_inf, poblacion,
                            "limites_inf", "poblacion")
  .DemBas_ud_no_na(limites_inf, "limites_inf")
  .DemBas_ud_no_na(poblacion, "poblacion")
  if (any(poblacion < 0) || !is.finite(sum(poblacion)) || sum(poblacion) <= 0) {
    stop("`poblacion` debe ser no negativa con suma positiva", call. = FALSE)
  }
  if (amplitud <= 0) {
    stop("`amplitud` debe ser positiva", call. = FALSE)
  }
  if (is.unsorted(limites_inf, strictly = TRUE)) {
    stop("`limites_inf` debe estar en orden creciente", call. = FALSE)
  }
  mitad <- sum(poblacion) / 2
  ac <- cumsum(poblacion)
  i <- which(ac >= mitad)[1]
  if (is.na(i)) {
    stop("No se alcanza la mitad de la poblacion", call. = FALSE)
  }
  previo <- if (i > 1L) ac[i - 1L] else 0
  as.numeric(limites_inf[i] + (mitad - previo) / poblacion[i] * amplitud)
}

# 5. Cociente de localizacion ----------------------------------------------------

#' Cociente de localizacion
#'
#' Cociente entre la proporcion de un subconjunto en una region y la misma
#' proporcion en el conjunto nacional,
#' \eqn{CL_i = (p_{i} / P_{i}) / (\sum p / \sum P)}. Valores mayores que 1
#' indican concentracion superior a la media.
#'
#' @details Por defecto los totales se calculan como `sum(pob_regional)` y
#' `sum(pob_nacional)`. Si se facilitan explicitamente (por ejemplo los totales
#' nacionales publicados), deben ser escalares positivos. Es vectorial sobre
#' regiones.
#'
#' @param pob_regional Vector numerico no negativo con el subconjunto regional
#'   (por ejemplo licenciados universitarios por CCAA).
#' @param pob_nacional Vector numerico no negativo con el total regional de
#'   referencia (por ejemplo ocupados por CCAA), de la misma longitud que
#'   `pob_regional`.
#' @param total_regional Total del subconjunto a escala nacional. Si es `NULL`,
#'   se calcula como `sum(pob_regional)`.
#' @param total_nacional Total de la poblacion de referencia a escala nacional.
#'   Si es `NULL`, se calcula como `sum(pob_nacional)`.
#'
#' @return Vector numerico de cocientes de localizacion, de la misma longitud
#'   que `pob_regional` (conserva sus nombres si los tiene).
#'
#' @examples
#' lic <- c(204380, 415451)
#' ocu <- c(2500360, 2445701)
#' DemBas_cociente_localizacion(lic, ocu)
#' DemBas_cociente_localizacion(lic, ocu, 1675851, 16329713)
#'
#' @export
DemBas_cociente_localizacion <- function(pob_regional, pob_nacional,
                                         total_regional = NULL,
                                         total_nacional = NULL) {
  .DemBas_check_numerico(pob_regional, "pob_regional")
  .DemBas_check_numerico(pob_nacional, "pob_nacional")
  .DemBas_ud_misma_longitud(pob_regional, pob_nacional,
                            "pob_regional", "pob_nacional")
  .DemBas_ud_no_na(pob_regional, "pob_regional")
  .DemBas_ud_no_na(pob_nacional, "pob_nacional")
  if (any(pob_regional < 0) || any(pob_nacional < 0)) {
    stop("Las poblaciones no pueden ser negativas", call. = FALSE)
  }
  if (is.null(total_regional)) total_regional <- sum(pob_regional)
  if (is.null(total_nacional)) total_nacional <- sum(pob_nacional)
  .DemBas_check_escalar(total_regional, "total_regional")
  .DemBas_check_escalar(total_nacional, "total_nacional")
  if (total_regional <= 0 || total_nacional <= 0) {
    stop("Los totales deben ser estrictamente positivos", call. = FALSE)
  }
  res <- (pob_regional / total_regional) / (pob_nacional / total_nacional)
  res[!is.finite(res)] <- NA_real_
  if (!is.null(names(pob_regional))) names(res) <- names(pob_regional)
  res
}

# 6. Tipologia de ramas de actividad ---------------------------------------------

#' Tipologia de poblaciones segun las ramas de actividad
#'
#' Calcula, para cada rama de actividad, la media y la desviacion estandar
#' muestral de los porcentajes entre territorios, asi como el umbral
#' `media + DE` que detecta concentracion alta. Clasifica cada territorio como
#' `"especializada"` cuando alguna de sus ramas supera su umbral.
#'
#' @details Acepta una matriz o `data.frame` con filas = territorios y
#' columnas = ramas, o un vector unico (un solo territorio con tantas ramas
#' como elementos; `nombres` nombra entonces las ramas). Si solo hay un
#' territorio la desviacion estandar muestral y el umbral son `NA_real_`, y la
#' clasificacion tambien es `NA_character_`.
#'
#' El resultado esta en formato largo: una fila por combinacion territorio x
#' rama, con las estadisticas de la rama repetidas y la rama dominante y
#' clasificacion de cada territorio.
#'
#' @param porcentajes Matriz o `data.frame` de porcentajes por rama
#'   (filas = territorios, columnas = ramas), o vector numerico de porcentajes
#'   de un unico territorio.
#' @param nombres Vector opcional de nombres: para una matriz/data.frame
#'   nombra las filas (territorios); para un vector nombra las ramas.
#' @param umbral Regla de umbral; actualmente solo `"media_de"`
#'   (\eqn{media + DE} por rama).
#'
#' @return `data.frame` con columnas `Territorio`, `Rama`, `Porcentaje`,
#'   `Media`, `DE`, `Umbral`, `Supera_umbral`, `rama_dominante` y
#'   `clasificacion` (`"especializada"` o `"no_especializada"`).
#'
#' @examples
#' p <- matrix(c(12.5, 11.6, 13.4, 62.5,
#'                0.8, 13.5,  9.6, 76.1), nrow = 2, byrow = TRUE,
#'              dimnames = list(c("Andalucia", "Madrid"),
#'                              c("Ag", "Ind", "Cons", "Serv")))
#' DemBas_tipologia_ramas(p)
#' DemBas_tipologia_ramas(c(12.5, 11.6, 13.4, 62.5),
#'                        nombres = c("Ag", "Ind", "Cons", "Serv"))
#'
#' @export
DemBas_tipologia_ramas <- function(porcentajes, nombres = NULL,
                                   umbral = "media_de") {
  umbral <- match.arg(umbral, "media_de")
  if (is.vector(porcentajes) && !is.list(porcentajes)) {
    .DemBas_check_numerico(porcentajes, "porcentajes")
    .DemBas_ud_no_na(porcentajes, "porcentajes")
    p <- matrix(as.numeric(porcentajes), nrow = 1L)
    colnames(p) <- if (!is.null(nombres)) {
      if (length(nombres) != ncol(p)) {
        stop("`nombres` debe tener la misma longitud que `porcentajes`",
             call. = FALSE)
      }
      as.character(nombres)
    } else {
      paste0("Rama", seq_len(ncol(p)))
    }
    rownames(p) <- "Territorio1"
  } else if (is.matrix(porcentajes) || is.data.frame(porcentajes)) {
    p <- as.matrix(porcentajes)
    if (!is.numeric(p)) {
      stop("`porcentajes` debe ser numerico", call. = FALSE)
    }
    .DemBas_ud_no_na(p, "porcentajes")
    if (nrow(p) < 1L || ncol(p) < 1L) {
      stop("`porcentajes` debe tener al menos una fila y una columna",
           call. = FALSE)
    }
    if (is.null(colnames(p))) colnames(p) <- paste0("Rama", seq_len(ncol(p)))
    if (!is.null(nombres)) {
      if (length(nombres) != nrow(p)) {
        stop("`nombres` debe tener la misma longitud que el numero de filas",
             call. = FALSE)
      }
      rownames(p) <- as.character(nombres)
    } else if (is.null(rownames(p))) {
      rownames(p) <- paste0("Territorio", seq_len(nrow(p)))
    }
  } else {
    stop("`porcentajes` debe ser un vector, matriz o data.frame numerico",
         call. = FALSE)
  }

  media <- colMeans(p)
  de <- if (nrow(p) > 1L) apply(p, 2L, stats::sd) else rep(NA_real_, ncol(p))
  umbrales <- media + de
  dom <- colnames(p)[max.col(p, ties.method = "first")]
  supera <- sweep(p, 2L, umbrales, ">")
  clasif <- ifelse(rowSums(supera, na.rm = TRUE) > 0,
                   "especializada", "no_especializada")
  if (nrow(p) == 1L) clasif <- NA_character_

  idx <- expand.grid(territorio = seq_len(nrow(p)), rama = seq_len(ncol(p)))
  data.frame(
    Territorio = rep(rownames(p), times = ncol(p)),
    Rama = rep(colnames(p), each = nrow(p)),
    Porcentaje = as.vector(p),
    Media = rep(media, each = nrow(p)),
    DE = rep(de, each = nrow(p)),
    Umbral = rep(umbrales, each = nrow(p)),
    Supera_umbral = as.vector(supera),
    rama_dominante = rep(dom, times = ncol(p)),
    clasificacion = rep(clasif, times = ncol(p)),
    stringsAsFactors = FALSE,
    row.names = NULL
  )
}

# 7. Completar una celda de una tabla de vida abreviada --------------------------

.DemBas_ud_amplitud_fila <- function(tabla, i, amplitud = NULL, col_n = NULL) {
  nfil <- nrow(tabla)
  if (!is.null(amplitud)) {
    if (length(amplitud) == 1L) {
      amp <- rep(amplitud, nfil)
    } else if (length(amplitud) == nfil) {
      amp <- as.numeric(amplitud)
    } else {
      stop("`amplitud` debe ser escalar o tener la longitud de `tabla`",
           call. = FALSE)
    }
    return(amp[i])
  }
  if (!is.null(col_n)) return(as.numeric(tabla[[col_n]][i]))
  col_edad <- intersect(c("Edad", "edad", "x"), names(tabla))
  if (length(col_edad) > 0L && is.numeric(tabla[[col_edad[1]]])) {
    ed <- tabla[[col_edad[1]]]
    if (i < nfil && is.finite(ed[i + 1L])) return(ed[i + 1L] - ed[i])
    if (i > 1L && is.finite(ed[i - 1L])) return(ed[i] - ed[i - 1L])
  }
  NA_real_
}

#' Completar una celda perdida de una tabla de vida abreviada
#'
#' Rellena una unica celda `NA` de una tabla de vida abreviada a partir de las
#' relaciones entre columnas y de las filas vecinas. Devuelve la tabla con la
#' celda completada, sin modificar ninguna otra casilla.
#'
#' @details Las relaciones utilizadas (con `n` la amplitud del intervalo) son:
#' \itemize{
#'   \item \eqn{l_{x+n} = l_x - {}_n d_x} (o \eqn{l_x - n\,d_x} si la tabla
#'     trae una columna `dx` de defunciones anuales);
#'   \item \eqn{{}_n L_x = (n/2)(l_x + l_{x+n})};
#'   \item \eqn{T_x = T_{x+n} + {}_n L_x};
#'   \item \eqn{e_x = T_x / l_x};
#'   \item \eqn{{}_n q_x = {}_n d_x / l_x} (o \eqn{1 - {}_n p_x});
#'   \item \eqn{{}_n p_x = 1 - {}_n q_x}.
#' }
#'En la tabla de vida abreviada estandar del paquete, `ndx` son las defunciones
#'totales del intervalo (\eqn{{}_n d_x = l_x {}_n q_x}), de modo que
#'\eqn{l(x+n) = lx - ndx}. Se admiten alias (`qx`/`px`/`Lx`/`dx`) y se produce
#'un error explicito si no hay datos vecinos suficientes para despejar la celda.
#'
#' @param tabla `data.frame` o tibble con la tabla de vida abreviada.
#' @param edad Etiqueta de la fila cuya celda se va a completar (valor unico
#'   de la columna de edades).
#' @param columna Nombre de la columna a completar (`lx`, `ndx`, `nqx`, `npx`,
#'   `nLx`, `Tx`, `ex`, o sus alias `dx`, `qx`, `px`, `Lx`).
#' @param nMx Vector opcional con las tasas centralizadas de mortalidad del
#'   intervalo (en tanto por uno, no por mil), de la longitud de `tabla`; se
#'   usa como ultimo recurso para `nqx` y `nLx` en la ultima fila.
#' @param amplitud Numero o vector opcional con la amplitud `n` de cada fila;
#'   por defecto se toma de la columna `n` o de las diferencias de edades.
#'
#' @return La tabla original con la celda indicada completada.
#'
#' @examples
#' tb <- data.frame(
#'   Edad = c("0", "1", "5", "10"),
#'   n = c(1, 4, 5, 5),
#'   nqx = c(0.00391, 0.00108, NA, 0.00080),
#'   npx = c(0.99609, NA, 0.99935, 0.99920),
#'   lx = c(100000, 99609, 99501, NA),
#'   ndx = c(391, 108, 65, 80),
#'   nLx = c(99726, 398220, 497345, NA),
#'   Tx = c(7959166, 7859439, 7461219, 6963875),
#'   ex = c(79.59, 78.90, 74.99, NA),
#'   stringsAsFactors = FALSE
#' )
#' DemBas_completar_celda_tba(tb, "5", "nqx")$nqx[3]
#' DemBas_completar_celda_tba(tb, "10", "lx")$lx[4]
#'
#' @export
DemBas_completar_celda_tba <- function(tabla, edad, columna,
                                       nMx = NULL, amplitud = NULL) {
  if (!is.data.frame(tabla)) {
    stop("`tabla` debe ser un data.frame o tibble", call. = FALSE)
  }
  if (nrow(tabla) < 2L) {
    stop("`tabla` debe tener al menos dos filas", call. = FALSE)
  }
  col_edad <- .DemBas_ud_columna(tabla, c("Edad", "edad", "x"))
  idx <- which(as.character(tabla[[col_edad]]) == as.character(edad))
  if (length(idx) != 1L) {
    stop("`edad` debe identificar una unica fila de `tabla`", call. = FALSE)
  }
  i <- idx
  alias <- list(
    lx = "lx", ndx = c("ndx", "dx"), dx = c("dx", "ndx"),
    nqx = c("nqx", "qx"), qx = c("qx", "nqx"),
    npx = c("npx", "px"), px = c("px", "npx"),
    nLx = c("nLx", "Lx"), Lx = c("Lx", "nLx"),
    Tx = "Tx", ex = "ex", nMx = c("nMx", "nMx1000")
  )
  if (!is.character(columna) || length(columna) != 1L ||
      !columna %in% names(alias)) {
    stop("`columna` no reconocida; use lx, ndx, nqx, npx, nLx, Tx o ex",
         call. = FALSE)
  }
  col_dest <- .DemBas_ud_columna(tabla, alias[[columna]])
  if (!is.na(tabla[[col_dest]][i])) {
    stop("La celda indicada ya esta completa (no es NA)", call. = FALSE)
  }
  if (!is.null(nMx)) {
    .DemBas_check_numerico(nMx, "nMx")
    if (length(nMx) != nrow(tabla)) {
      stop("`nMx` debe tener la misma longitud que `tabla`", call. = FALSE)
    }
  }
  col_n <- if ("n" %in% names(tabla)) "n" else NULL
  n_i <- .DemBas_ud_amplitud_fila(tabla, i, amplitud, col_n)
  n_ant <- if (i > 1L) .DemBas_ud_amplitud_fila(tabla, i - 1L, amplitud, col_n) else NA_real_

  getv <- function(cand, k) {
    if (is.null(k) || k < 1L || k > nrow(tabla)) return(NULL)
    cc <- intersect(cand, names(tabla))
    if (length(cc) == 0L) return(NULL)
    v <- tabla[[cc[1]]][k]
    if (is.null(v) || is.na(v)) NULL else as.numeric(v)
  }
  columnas_tabla <- function() paste(names(tabla), collapse = ", ")

  valor <- NULL
  lx <- getv("lx", i)
  nd_i <- getv("ndx", i)
  dx_i <- getv("dx", i)
  def_intervalo_i <- if (!is.null(nd_i)) nd_i else {
    if (!is.null(dx_i) && is.finite(n_i)) n_i * dx_i else NULL
  }

  if (col_dest == "lx") {
    lx_ant <- getv("lx", i - 1L)
    nd_ant <- getv("ndx", i - 1L)
    dx_ant <- getv("dx", i - 1L)
    if (!is.null(lx_ant) && !is.null(nd_ant)) {
      valor <- lx_ant - nd_ant
    } else if (!is.null(lx_ant) && !is.null(dx_ant) && is.finite(n_ant)) {
      valor <- lx_ant - n_ant * dx_ant
    }
    if (is.null(valor)) {
      Tx_i <- getv("Tx", i); ex_i <- getv("ex", i)
      if (!is.null(Tx_i) && !is.null(ex_i) && ex_i > 0) valor <- Tx_i / ex_i
    }
    if (is.null(valor)) {
      lx_sig <- getv("lx", i + 1L)
      if (!is.null(lx_sig) && !is.null(def_intervalo_i)) {
        valor <- lx_sig + def_intervalo_i
      }
    }
    if (is.null(valor)) {
      nLx_i <- getv(c("nLx", "Lx"), i); lx_sig <- getv("lx", i + 1L)
      if (!is.null(nLx_i) && !is.null(lx_sig) && is.finite(n_i) && n_i > 0) {
        valor <- (2 / n_i) * nLx_i - lx_sig
      }
    }
  } else if (col_dest %in% c("ndx", "dx")) {
    nq_i <- getv(c("nqx", "qx"), i)
    es_anual <- col_dest == "dx" && is.finite(n_i) && n_i > 0 &&
      ("n" %in% names(tabla) || !is.null(amplitud))
    if (!is.null(lx) && !is.null(nq_i)) {
      total <- lx * nq_i
      valor <- if (es_anual) total / n_i else total
    }
    if (is.null(valor)) {
      lx_sig <- getv("lx", i + 1L)
      if (!is.null(lx) && !is.null(lx_sig)) {
        valor <- (lx - lx_sig) / if (es_anual) n_i else 1
      }
    }
  } else if (col_dest %in% c("nqx", "qx")) {
    np_i <- getv(c("npx", "px"), i)
    if (!is.null(np_i)) {
      valor <- 1 - np_i
    } else if (!is.null(lx) && !is.null(def_intervalo_i)) {
      valor <- def_intervalo_i / lx
    }
    if (is.null(valor) && !is.null(lx)) {
      lx_sig <- getv("lx", i + 1L)
      if (!is.null(lx_sig)) valor <- (lx - lx_sig) / lx
    }
    if (is.null(valor) && is.finite(n_i) && n_i > 0) {
      mx <- if (!is.null(nMx)) nMx[i] else NULL
      if (is.null(mx)) {
        cmx <- intersect(c("nMx", "nMx1000"), names(tabla))
        if (length(cmx) > 0L) {
          vmx <- tabla[[cmx[1]]][i]
          mx <- if (cmx[1] == "nMx1000") vmx / 1000 else vmx
        }
      }
      if (!is.null(mx) && !is.na(mx)) valor <- 2 * n_i * mx / (2 + n_i * mx)
    }
  } else if (col_dest %in% c("npx", "px")) {
    nq_i <- getv(c("nqx", "qx"), i)
    if (!is.null(nq_i)) valor <- 1 - nq_i
    if (is.null(valor) && !is.null(lx)) {
      lx_sig <- getv("lx", i + 1L)
      if (!is.null(lx_sig)) valor <- lx_sig / lx
    }
  } else if (col_dest %in% c("nLx", "Lx")) {
    Tx_i <- getv("Tx", i); Tx_sig <- getv("Tx", i + 1L)
    if (!is.null(Tx_i) && !is.null(Tx_sig)) {
      valor <- Tx_i - Tx_sig
    }
    if (is.null(valor) && !is.null(lx) && is.finite(n_i) && n_i > 0) {
      lx_sig <- getv("lx", i + 1L)
      if (!is.null(lx_sig)) valor <- (n_i / 2) * (lx + lx_sig)
    }
    if (is.null(valor) && !is.null(lx) && is.finite(n_i)) {
      lx_sig <- getv("lx", i + 1L)
      if (!is.null(lx_sig)) {
        if (i == 1L && n_i == 1) valor <- 0.3 * lx + 0.7 * lx_sig
        if (i == 2L && n_i == 4) valor <- 0.4 * lx + 0.6 * lx_sig
      }
    }
    if (is.null(valor) && !is.null(nMx)) {
      mx <- nMx[i]
      if (i < nrow(tabla) && !is.null(lx) &&
          !is.na(mx) && mx > 0) valor <- lx / mx
    }
  } else if (col_dest == "Tx") {
    Tx_sig <- getv("Tx", i + 1L); nLx_i <- getv(c("nLx", "Lx"), i)
    if (!is.null(Tx_sig) && !is.null(nLx_i)) valor <- Tx_sig + nLx_i
    if (is.null(valor)) {
      Tx_ant <- getv("Tx", i - 1L); nLx_ant <- getv(c("nLx", "Lx"), i - 1L)
      if (!is.null(Tx_ant) && !is.null(nLx_ant)) valor <- Tx_ant - nLx_ant
    }
    if (is.null(valor) && !is.null(lx)) {
      ex_i <- getv("ex", i)
      if (!is.null(ex_i)) valor <- lx * ex_i
    }
  } else if (col_dest == "ex") {
    Tx_i <- getv("Tx", i)
    if (!is.null(Tx_i) && !is.null(lx) && lx > 0) valor <- Tx_i / lx
  } else if (col_dest %in% c("nMx", "nMx1000")) {
    nq_i <- getv(c("nqx", "qx"), i)
    if (!is.null(nq_i) && !is.null(lx) && is.finite(n_i) && n_i > 0 &&
        nq_i < 1) {
      valor <- 2 * nq_i / (n_i * (1 - nq_i))
      if (col_dest == "nMx1000") valor <- valor * 1000
    }
    if (is.null(valor)) {
      nd_i <- getv(c("ndx", "dx"), i)
      if (!is.null(nd_i) && !is.null(lx) && is.finite(n_i) && n_i > 0 &&
          lx > nd_i / 2) {
        valor <- nd_i / (n_i * (lx - nd_i / 2))
        if (col_dest == "nMx1000") valor <- valor * 1000
      }
    }
  }

  if (is.null(valor) || !is.finite(valor)) {
    stop(sprintf(
      "No hay datos vecinos suficientes para completar `%s` en la edad %s (columnas: %s)",
      col_dest, as.character(edad), columnas_tabla()
    ), call. = FALSE)
  }
  tabla[[col_dest]][i] <- valor
  tabla
}

# 8. Tabla de vida completa de un tramo no cerrado -------------------------------

#' Tabla de vida completa de un tramo no cerrado
#'
#' Construye la tabla de vida completa de un tramo de edades simples cuyo
#' ultimo grupo **no es abierto**: se facilitan `L_ult` y `T_ult` y, por tanto,
#' no se fuerza `q_ult = 1` ni `L_ult = l_ult / Mx_ult`.
#'
#' @details Se aplica \eqn{q_x = 2 M_x / (2 + M_x)} en todas las filas,
#' \eqn{p_x = 1 - q_x}, \eqn{l_{x+1} = l_x p_x} hacia delante desde `l0`,
#' \eqn{d_x = l_x q_x}, \eqn{L_0 = f_0 l_0 + (1 - f_0) l_1},
#' \eqn{L_1 = f_1 l_1 + (1 - f_1) l_2}, \eqn{L_x = (l_x + l_{x+1})/2} en el
#' resto de filas intermedias, \eqn{L_{ult} = L\_ult}, \eqn{T_{ult} = T\_ult}
#' y \eqn{T_x = T_{x+1} + L_x} hacia atras. Finalmente \eqn{e_x = T_x / l_x}.
#'
#' @param Mx Vector numerico con las tasas centralizadas de mortalidad por
#'   edad simple, en tanto por uno (no por mil), de longitud >= 3.
#' @param L_ult Valor numerico no negativo con las personas-ano vividas en la
#'   ultima edad del tramo.
#' @param T_ult Valor numerico no negativo con el tiempo por vivir a la ultima
#'   edad del tramo.
#' @param l0 Radix de la tabla. Por defecto 100000.
#' @param f0 Fraccion de ano vivido en la edad 0 (coeficiente de Greville).
#'   Por defecto 0.3.
#' @param f1 Fraccion de ano vivido en la edad 1. Por defecto 0.4.
#' @param edades Vector opcional con las etiquetas de edad, de la misma longitud
#'   que `Mx`. Por defecto `0:(length(Mx) - 1)` como caracter.
#'
#' @return Tibble con columnas `Edad`, `Mx1000`, `qx`, `px`, `lx`, `dx`, `Lx`,
#'   `Tx` y `ex`.
#'
#' @examples
#' Mx <- c(1769, 143, 101, 88, 69) / c(117724, 121143, 125743, 129258, 137559)
#' DemBas_tablavida_completa_tramo(Mx, L_ult = 98209, T_ult = 6562207)
#'
#' @export
DemBas_tablavida_completa_tramo <- function(Mx, L_ult, T_ult,
                                            l0 = 100000, f0 = 0.3, f1 = 0.4,
                                            edades = NULL) {
  .DemBas_check_numerico(Mx, "Mx")
  .DemBas_check_escalar(L_ult, "L_ult")
  .DemBas_check_escalar(T_ult, "T_ult")
  .DemBas_check_escalar(l0, "l0")
  .DemBas_check_escalar(f0, "f0")
  .DemBas_check_escalar(f1, "f1")
  .DemBas_ud_no_na(Mx, "Mx")
  if (length(Mx) < 3L) {
    stop("`Mx` debe tener al menos tres edades", call. = FALSE)
  }
  if (any(Mx < 0) || any(!is.finite(Mx))) {
    stop("`Mx` debe ser finito y no negativo", call. = FALSE)
  }
  if (L_ult < 0 || T_ult < 0 || l0 <= 0) {
    stop("`L_ult` y `T_ult` deben ser no negativos y `l0` positivo",
         call. = FALSE)
  }
  if (f0 < 0 || f0 > 1 || f1 < 0 || f1 > 1) {
    stop("`f0` y `f1` deben estar entre 0 y 1", call. = FALSE)
  }
  n <- length(Mx)
  if (is.null(edades)) {
    edades <- as.character(0:(n - 1L))
  } else {
    if (length(edades) != n) {
      stop("`edades` debe tener la misma longitud que `Mx`", call. = FALSE)
    }
    edades <- as.character(edades)
  }

  qx <- 2 * Mx / (2 + Mx)
  px <- 1 - qx
  lx <- numeric(n)
  lx[1L] <- l0
  for (i in 2L:n) lx[i] <- lx[i - 1L] * px[i - 1L]
  dx <- lx * qx

  Lx <- numeric(n)
  Lx[1L] <- f0 * l0 + (1 - f0) * lx[2L]
  Lx[2L] <- f1 * lx[2L] + (1 - f1) * lx[3L]
  if (n > 3L) {
    for (i in 3L:(n - 1L)) Lx[i] <- (lx[i] + lx[i + 1L]) / 2
  }
  Lx[n] <- L_ult

  Tx <- numeric(n)
  Tx[n] <- T_ult
  for (i in seq.int(n - 1L, 1L, by = -1L)) Tx[i] <- Tx[i + 1L] + Lx[i]
  ex <- Tx / lx

  tibble::tibble(
    Edad = edades,
    Mx1000 = Mx * 1000,
    qx = qx,
    px = px,
    lx = lx,
    dx = dx,
    Lx = Lx,
    Tx = Tx,
    ex = ex
  )
}
