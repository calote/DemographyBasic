# Nupcialidad: tasas, indicadores sint\u00e9ticos y edad media al matrimonio ----
#
# Procedimientos espec\u00edficos de nupcialidad (Tema 5 de los apuntes), que
# complementan las tasas gen\u00e9ricas de `R/demografia.R`. Los flujos de
# matrimonios se expresan siempre en n\u00famero de matrimonios (un matrimonio
# implica un var\u00f3n y una mujer, luego el mismo flujo vale para cada sexo)
# y las tasas se dan por cada 1000 personas.

.DemBas_check_numerico <- function(x, nombre) {
  if (!is.numeric(x)) {
    stop(sprintf("`%s` debe ser un valor o vector num\u00e9rico", nombre), call. = FALSE)
  }
  invisible(x)
}

.DemBas_check_escalar <- function(x, nombre) {
  .DemBas_check_numerico(x, nombre)
  if (length(x) != 1L || !is.finite(x)) {
    stop(sprintf("`%s` debe ser un \u00fanico n\u00famero finito", nombre), call. = FALSE)
  }
  invisible(x)
}

.DemBas_check_longitud <- function(x, y, nx, ny) {
  lx <- length(x)
  ly <- length(y)
  if (lx != ly && lx != 1L && ly != 1L) {
    stop(sprintf(
      "`%s` (longitud %d) y `%s` (longitud %d) deben tener la misma longitud o ser escalares",
      nx, lx, ny, ly
    ), call. = FALSE)
  }
  invisible(TRUE)
}

.DemBas_check_denominador <- function(den, nombre) {
  if (any(!is.finite(den)) || any(den <= 0)) {
    stop(sprintf("El %s debe ser finito y positivo", nombre), call. = FALSE)
  }
  invisible(TRUE)
}


#' Calcula la población media de un período a partir de los extremos
#'
#' Media aritmética de la población al inicio y al final del período,
#' \eqn{\bar P = (P_{\mathrm{ini}} + P_{\mathrm{fin}})/2}. Es el denominador
#' habitual de las tasas brutas de nupcialidad y de otros eventos.
#'
#' @param pob_ini Valor o vector numérico con la población al inicio
#'   del período.
#' @param pob_fin Valor o vector numérico con la población al final
#'   del período. Debe tener la misma longitud que `pob_ini` o ser escalar.
#'
#' @return Valor o vector numérico con la población media.
#'
#' @examples
#' DemBas_pob_media_t(42600000, 42700000)
#' DemBas_pob_media_t(c(1000, 2000), c(1100, 2200))
#'
#' @export
DemBas_pob_media_t <- function(pob_ini, pob_fin) {
  .DemBas_check_numerico(pob_ini, "pob_ini")
  .DemBas_check_numerico(pob_fin, "pob_fin")
  .DemBas_check_longitud(pob_ini, pob_fin, "pob_ini", "pob_fin")
  (pob_ini + pob_fin) / 2
}


#' Calcula la tasa bruta de nupcialidad (TBNup)
#'
#' Relación entre los matrimonios ocurridos en el período y la población
#' media total, expresada en matrimonios por cada 1000 habitantes:
#' \eqn{TBNup_t = 1000 \cdot M_t / \bar P_t}. La población media puede
#' facilitarse directamente o calcularse a partir de la población inicial
#' y final con [DemBas_pob_media_t()].
#'
#' @param M_t Valor o vector numérico con el número de matrimonios
#'   en el período t.
#' @param PobMedia_t Valor o vector numérico opcional con la población
#'   media en el período t. Si es `NULL` se calcula con `pob_ini` y
#'   `pob_fin`.
#' @param pob_ini Valor o vector numérico opcional con la población al
#'   inicio del período, usado solo si `PobMedia_t` es `NULL`.
#' @param pob_fin Valor o vector numérico opcional con la población al
#'   final del período, usado solo si `PobMedia_t` es `NULL`.
#'
#' @return Valor o vector numérico con la TBNup en tantos por mil.
#'
#' @examples
#' DemBas_dem_TBNup_t(M_t = 216149, PobMedia_t = 42640220)
#' DemBas_dem_TBNup_t(M_t = 216149, pob_ini = 42600000, pob_fin = 42680440)
#'
#' @export
DemBas_dem_TBNup_t <- function(M_t, PobMedia_t = NULL,
                               pob_ini = NULL, pob_fin = NULL) {
  if (is.null(PobMedia_t)) {
    if (is.null(pob_ini) || is.null(pob_fin)) {
      stop("Si `PobMedia_t` es NULL hay que proporcionar `pob_ini` y `pob_fin`",
           call. = FALSE)
    }
    PobMedia_t <- DemBas_pob_media_t(pob_ini, pob_fin)
  }
  .DemBas_check_numerico(M_t, "M_t")
  .DemBas_check_numerico(PobMedia_t, "PobMedia_t")
  .DemBas_check_longitud(M_t, PobMedia_t, "M_t", "PobMedia_t")
  .DemBas_check_denominador(PobMedia_t, "poblaci\u00f3n media")
  DemBas_dem_TasaBruta_t(M_t, PobMedia_t)
}


#' Calcula la tasa general de nupcialidad (TGNup)
#'
#' Relación entre los matrimonios del período y la población de 15 y
#' más años, expresada en matrimonios por cada 1000 personas en edad
#' legal para contraer matrimonio. El denominador es `Pob15plus_t` si se
#' proporciona; en su defecto se calcula como `PobMedia_t - PobMen15_t`,
#' obteniendo `PobMedia_t` de `pob_ini` y `pob_fin` si hiciera falta.
#'
#' @param M_t Valor o vector numérico con el número de matrimonios
#'   en el período t.
#' @param PobMedia_t Valor o vector numérico opcional con la población
#'   media total, usado solo si no se da `Pob15plus_t`.
#' @param PobMen15_t Valor o vector numérico opcional con la población
#'   media menor de 15 años, usado para obtener la población de 15 y más
#'   años cuando no se da `Pob15plus_t`.
#' @param Pob15plus_t Valor o vector numérico opcional con la población
#'   media de 15 y más años; tiene prioridad sobre las demás formas de
#'   obtener el denominador.
#' @param pob_ini Valor o vector numérico opcional con la población al
#'   inicio del período, usado para calcular `PobMedia_t` si no se da ni
#'   `Pob15plus_t` ni `PobMedia_t`.
#' @param pob_fin Valor o vector numérico opcional con la población al
#'   final del período, usado junto a `pob_ini` en el mismo caso.
#'
#' @return Valor o vector numérico con la TGNup en tantos por mil.
#'
#' @examples
#' DemBas_dem_TGNup_t(M_t = 216149, Pob15plus_t = 36440417)
#' DemBas_dem_TGNup_t(M_t = 216149, PobMedia_t = 42640220, PobMen15_t = 6199803)
#' DemBas_dem_TGNup_t(M_t = 216149, PobMen15_t = 6199803,
#'                    pob_ini = 42600000, pob_fin = 42680440)
#'
#' @export
DemBas_dem_TGNup_t <- function(M_t, PobMedia_t = NULL, PobMen15_t = NULL,
                               Pob15plus_t = NULL, pob_ini = NULL,
                               pob_fin = NULL) {
  if (is.null(Pob15plus_t)) {
    if (is.null(PobMedia_t)) {
      if (is.null(pob_ini) || is.null(pob_fin)) {
        stop("Sin `Pob15plus_t` ni `PobMedia_t` hay que dar `pob_ini` y `pob_fin`",
             call. = FALSE)
      }
      PobMedia_t <- DemBas_pob_media_t(pob_ini, pob_fin)
    }
    if (is.null(PobMen15_t)) {
      stop("Sin `Pob15plus_t` hay que proporcionar `PobMen15_t`",
           call. = FALSE)
    }
    .DemBas_check_numerico(PobMedia_t, "PobMedia_t")
    .DemBas_check_numerico(PobMen15_t, "PobMen15_t")
    .DemBas_check_longitud(PobMedia_t, PobMen15_t, "PobMedia_t", "PobMen15_t")
    den <- PobMedia_t - PobMen15_t
  } else {
    .DemBas_check_numerico(Pob15plus_t, "Pob15plus_t")
    den <- Pob15plus_t
  }
  .DemBas_check_numerico(M_t, "M_t")
  .DemBas_check_longitud(M_t, den, "M_t", "denominador de 15 y m\u00e1s a\u00f1os")
  .DemBas_check_denominador(den, "denominador de 15 y m\u00e1s a\u00f1os")
  DemBas_dem_TasaGeneral_t(M_t, den)
}


#' Calcula tasas específicas de nupcialidad por edad y sexo (TENup)
#'
#' Tasa específica por mil para cada grupo de edad y sexo:
#' \eqn{TENup_{s,x,t} = 1000 \cdot M_{s,x,t} / P_{s,x,t}}. Con
#' `solteros = TRUE` los datos se interpretan como primeros matrimonios sobre
#' la población de solteros; ésto únicamente cambia la etiqueta
#' semántica del cálculo, no la fórmula.
#'
#' @param M_sx_t Valor o vector numérico con los matrimonios por edad y
#'   sexo en el período t (o los primeros matrimonios si `solteros = TRUE`).
#' @param Pob_sx_t Valor o vector numérico con la población media por
#'   edad y sexo (o la población de solteros si `solteros = TRUE`). Debe
#'   tener la misma longitud que `M_sx_t` o ser escalar.
#' @param solteros Lógico de longitud uno. `TRUE` indica que el cociente
#'   se refiere a primeros matrimonios sobre solteros; no modifica el valor
#'   devuelto.
#'
#' @return Vector numérico con las tasas específicas por 1000 personas.
#'
#' @examples
#' DemBas_dem_TENup_t(c(13795, 19438), c(369846, 351297))
#' DemBas_dem_TENup_t(c(13738, 19228), c(369846, 351297), solteros = TRUE)
#'
#' @export
DemBas_dem_TENup_t <- function(M_sx_t, Pob_sx_t, solteros = FALSE) {
  .DemBas_check_numerico(M_sx_t, "M_sx_t")
  .DemBas_check_numerico(Pob_sx_t, "Pob_sx_t")
  if (!is.logical(solteros) || length(solteros) != 1L || is.na(solteros)) {
    stop("`solteros` debe ser TRUE o FALSE", call. = FALSE)
  }
  .DemBas_check_longitud(M_sx_t, Pob_sx_t, "M_sx_t", "Pob_sx_t")
  .DemBas_check_denominador(Pob_sx_t, "denominador de poblaci\u00f3n")
  DemBas_dem_TasaEspecifica_t(M_sx_t, Pob_sx_t)
}


#' Calcula el índice sintético de nupcialidad (ISNup)
#'
#' Suma de las tasas específicas femeninas de nupcialidad por mil,
#' multiplicada por la amplitud de los grupos de edad:
#' \eqn{ISNup = a \cdot \sum_x 1000 \cdot M_x / P_x}. Se interpreta como el
#' número ficticio de matrimonios que contraerían 1000 mujeres a lo
#' largo de su vida bajo el calendario de nupcialidad del período.
#'
#' @param M_x_t Vector numérico con los matrimonios de mujeres por grupo
#'   de edad x en el período t.
#' @param PobFem_x_t Vector numérico con la población femenina media
#'   por grupo de edad x. Debe tener la misma longitud que `M_x_t` o ser
#'   escalar.
#' @param amplitud Número positivo con la amplitud en años de los grupos
#'   de edad (5 para grupos quinquenales, 1 para edades simples).
#'
#' @return Un número con el ISNup en tantos por mil.
#'
#' @examples
#' DemBas_dem_ISNup_t(c(2369, 11423, 7682), c(201592, 196245, 186698),
#'                    amplitud = 5)
#'
#' @export
DemBas_dem_ISNup_t <- function(M_x_t, PobFem_x_t, amplitud = 5) {
  .DemBas_check_numerico(M_x_t, "M_x_t")
  .DemBas_check_numerico(PobFem_x_t, "PobFem_x_t")
  .DemBas_check_escalar(amplitud, "amplitud")
  if (amplitud <= 0) stop("`amplitud` debe ser positivo", call. = FALSE)
  .DemBas_check_longitud(M_x_t, PobFem_x_t, "M_x_t", "PobFem_x_t")
  .DemBas_check_denominador(PobFem_x_t, "denominador de poblaci\u00f3n femenina")
  tasas_por1000 <- DemBas_dem_TasaEspecifica_t(M_x_t, PobFem_x_t)
  amplitud * sum(tasas_por1000, na.rm = TRUE)
}


#' Calcula la edad media de un evento a partir de etiquetas de edad
#'
#' Construye las marcas de clase de cada grupo a partir de etiquetas de edad
#' numéricas y delega el cálculo de la media ponderada en
#' [DemBas_dem_EdadMedia_t()]. Por ejemplo, con `punto_medio = 0.5` la
#' etiqueta `"15-19"` da la marca 17,5 y la etiqueta `"15"` da 15,5. Los
#' extremos abiertos (`"<15"`, `"60+"`, `">=60"`, `"100+"`, `"85 y más"`,
#' etc.) se excluyen por defecto al no tener una marca de edad fiable.
#'
#' @param vEventos_x_t Vector numérico con el número de eventos
#'   (matrimonios, matrimonios de solteros, etc.) en cada grupo de edad.
#' @param etiquetas_x Vector de etiquetas de edad de la misma longitud que
#'   `vEventos_x_t`: textos como `"15-19"`, `"15"` o `"<15"`, o bien edades
#'   numéricas simples.
#' @param punto_medio Número finito que se suma a la marca de clase
#'   (por defecto 0,5, suponiendo distribución lineal dentro del año
#'   de edad).
#' @param excluir_abiertos Lógico de longitud uno. Si es `TRUE` (por
#'   defecto), se omiten los grupos con etiqueta abierta; si es `FALSE` y
#'   aparece algún extremo abierto, se produce un error al no poder
#'   asignarle marca.
#'
#' @return Un número con la edad media del evento en años.
#'
#' @examples
#' DemBas_dem_EdadMedia_abiertos_t(c(22, 108, 229, 40),
#'                                c("15", "16", "17", "60+"))
#' DemBas_dem_EdadMedia_abiertos_t(c(2369, 11423, 7682),
#'                                c("15-19", "20-24", "25-29"))
#'
#' @export
DemBas_dem_EdadMedia_abiertos_t <- function(vEventos_x_t, etiquetas_x,
                                            punto_medio = 0.5,
                                            excluir_abiertos = TRUE) {
  .DemBas_check_numerico(vEventos_x_t, "vEventos_x_t")
  .DemBas_check_escalar(punto_medio, "punto_medio")
  if (!is.logical(excluir_abiertos) || length(excluir_abiertos) != 1L ||
      is.na(excluir_abiertos)) {
    stop("`excluir_abiertos` debe ser TRUE o FALSE", call. = FALSE)
  }
  .DemBas_check_longitud(vEventos_x_t, etiquetas_x,
                         "vEventos_x_t", "etiquetas_x")

  if (is.numeric(etiquetas_x)) {
    marcas <- etiquetas_x + punto_medio
  } else {
    et <- as.character(etiquetas_x)
    abierto <- grepl("^\\s*(<=?|>=?)", et) |
      grepl("(\\+|\\bm[\u00e1a]s\\b|\\babierto\\b)\\s*$", et, ignore.case = TRUE)
    if (any(abierto) && !excluir_abiertos) {
      stop("Los extremos abiertos no tienen marca de edad: use `excluir_abiertos = TRUE`",
           call. = FALSE)
    }
    limpias <- gsub("\\s+a\\s+", "-", et, ignore.case = TRUE)
    limpias <- gsub("\\s+", "", limpias)
    limpias <- gsub("[\u2013\u2014]", "-", limpias)
    partes <- strsplit(limpias, "-", fixed = TRUE)
    marcas <- rep(NA_real_, length(et))
    for (i in seq_along(et)) {
      if (abierto[i]) next
      nums <- suppressWarnings(as.numeric(partes[[i]]))
      if (length(nums) == 2L && all(is.finite(nums))) {
        marcas[i] <- mean(nums) + punto_medio
      } else if (length(nums) == 1L && is.finite(nums)) {
        marcas[i] <- nums + punto_medio
      } else {
        stop(sprintf("Etiqueta de edad no reconocida: '%s'", et[i]), call. = FALSE)
      }
    }
  }

  ok <- is.finite(marcas)
  if (!any(ok)) {
    stop("No queda ning\u00fan grupo con marca de edad v\u00e1lida", call. = FALSE)
  }
  DemBas_dem_EdadMedia_t(vEventos_x_t[ok], marcas[ok])
}


#' Calcula la edad media al primer matrimonio (EMNup de solteros)
#'
#' Media ponderada de las marcas de edad por los matrimonios de solteros:
#' \eqn{EMNup_{solt} = \sum_x (x + 0,5) M_{solt,x} / \sum_x M_{solt,x}},
#' excluyendo los extremos abiertos (`<15`, `60+`, etc.) para los que no
#' puede asignarse una marca de edad fiable. Las marcas pueden facilitarse
#' como edades exactas (`edades_x`) o derivarse de etiquetas de grupo
#' (`etiquetas_x`) mediante [DemBas_dem_EdadMedia_abiertos_t()].
#'
#' @param M_solt_x_t Vector numérico con los matrimonios de solteros por
#'   grupo de edad o por edad exacta.
#' @param etiquetas_x Vector opcional de etiquetas de edad, de la misma
#'   longitud que `M_solt_x_t`. Se usa cuando `edades_x` es `NULL`.
#' @param edades_x Vector numérico opcional con las edades exactas de
#'   origen de los matrimonios; las marcas se calculan como
#'   `edades_x + punto_medio` y se excluyen los valores `NA` o no finitos.
#'   Tiene prioridad sobre `etiquetas_x`.
#' @param excluir_abiertos Lógico de longitud uno que se pasa a
#'   [DemBas_dem_EdadMedia_abiertos_t()] cuando se usan `etiquetas_x`.
#' @param punto_medio Número finito que se suma a la edad o marca de
#'   clase (por defecto 0,5).
#'
#' @return Un número con la edad media al primer matrimonio en años.
#'
#' @examples
#' DemBas_dem_EMNup_solt_t(c(22, 108, 229), edades_x = c(15, 16, 17))
#' DemBas_dem_EMNup_solt_t(c(22, 108, 229, 338),
#'                         etiquetas_x = c("15", "16", "17", "60+"))
#'
#' @export
DemBas_dem_EMNup_solt_t <- function(M_solt_x_t, etiquetas_x = NULL,
                                    edades_x = NULL, excluir_abiertos = TRUE,
                                    punto_medio = 0.5) {
  .DemBas_check_numerico(M_solt_x_t, "M_solt_x_t")
  .DemBas_check_escalar(punto_medio, "punto_medio")
  if (!is.null(edades_x)) {
    .DemBas_check_numerico(edades_x, "edades_x")
    .DemBas_check_longitud(M_solt_x_t, edades_x,
                           "M_solt_x_t", "edades_x")
    marcas <- edades_x + punto_medio
    ok <- is.finite(marcas) & is.finite(M_solt_x_t)
    if (!any(ok)) {
      stop("No queda ning\u00fan grupo con edad y matrimonios v\u00e1lidos",
           call. = FALSE)
    }
    return(DemBas_dem_EdadMedia_t(M_solt_x_t[ok], marcas[ok]))
  }
  if (is.null(etiquetas_x)) {
    stop("Hay que proporcionar `edades_x` o `etiquetas_x`", call. = FALSE)
  }
  DemBas_dem_EdadMedia_abiertos_t(M_solt_x_t, etiquetas_x = etiquetas_x,
                                  punto_medio = punto_medio,
                                  excluir_abiertos = excluir_abiertos)
}
