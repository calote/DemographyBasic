#
# PROYECCION POR COMPONENTES (METODO DE COHORTES) ------
#

## Proyección demográfica por componentes: la población se hace avanzar
## paso a paso aplicando, a cada grupo de edad y sexo, las hipótesis de
## fecundidad (nacimientos), mortalidad (supervivencia de una tabla de
## mortalidad) y migración neta. Es el procedimiento de los cuadros
## 11.1-11.11 de Susino (2016) y del capítulo de proyecciones de
## Vinuesa y Puga (2017): proyectar no es predecir, es condicionar a
## hipótesis declaradas por componente.


#' Proyección de población por el método de cohortes-componentes
#'
#' Hace avanzar una población por edad y sexo aplicando en cada paso,
#' en este orden:
#' \enumerate{
#'   \item Nacimientos: N = suma_x f_x * P_x^F (fecundidad por edad
#'     de la madre), repartidos entre sexos según `prop_mujeres`.
#'   \item Supervivencia: cada grupo pasa al siguiente con la razón de
#'     supervivencia de la tabla de mortalidad,
#'     p_x(paso) = l(x+paso)/l(x). El último grupo es abierto: sus
#'     supervivientes permanecen en él.
#'   \item Migración neta: se suma (resta) el saldo migratorio de cada
#'     edad y sexo en el grupo de destino.
#' }
#' El paso puede ser de 1 año (edades simples) o quinquenal (grupos de
#' cinco años, `paso = 5`), como en los cuadros de Susino: en ese caso
#' las tasas de fecundidad son nacimientos por mujer *durante el
#' quinquenio* y `supervivencia` son los $l_x$ de los inicios de grupo.
#'
#' Limitaciones: hipótesis constantes en todos los pasos; la migración
#' neta es la misma en cada paso; no hay estructura por estado civil ni
#' migraciones internacionales por origen/destino separadas.
#'
#' @param poblacion Data.frame `edad, sexo, poblacion`: población inicial.
#'   `sexo` admite "Mujer"/"Hombre" (también "F"/"M"); en la salida se
#'   normaliza a "Mujer"/"Hombre".
#' @param fecundidad Data.frame `edad, tasa`: nacimientos por mujer
#'   durante un paso, por edad de la madre. Las edades ausentes se tratan
#'   como cero.
#' @param supervivencia Data.frame `edad, sexo, lx`: supervivientes de la
#'   tabla de mortalidad por edad y sexo (debe cubrir `edad + paso` para
#'   todos los grupos salvo el último).
#' @param migracion_neta Data.frame `edad, sexo, valor` (opcional): saldo
#'   migratorio neto por paso y grupo de destino. `NULL` = cero.
#' @param n_anios Número de años a proyectar (en años de calendario; se
#'   divide en pasos de `paso` años).
#' @param paso Tamaño del paso en años: 1 (edades simples) o 5 (grupos
#'   quinquenales).
#' @param prop_mujeres Proporción de mujeres entre los nacimientos
#'   (por defecto 0.4878, unos 105 varones por cada 100 mujeres).
#' @param anio_inicial Año de la población inicial. Si se da, la salida
#'   incluye el año inicial y los años son de calendario; si no, los años
#'   son pasos acumulados (5, 10, ... si `paso = 5`).
#'
#' @return Lista con `proyeccion` (data.frame `anio, edad, sexo,
#'   poblacion`), `nacimientos` (data.frame `anio, nacimientos`) y
#'   `totales` (data.frame `anio, poblacion_total`).
#'
#' @examples
#' pob <- data.frame(
#'   edad = rep(0:2, 2),
#'   sexo = rep(c("Mujer", "Hombre"), each = 3),
#'   poblacion = c(100, 90, 80, 105, 95, 85))
#' fec <- data.frame(edad = 0:2, tasa = c(0, 0.5, 0.2))
#' sup <- data.frame(
#'   edad = rep(0:3, 2),
#'   sexo = rep(c("Mujer", "Hombre"), each = 4),
#'   lx = c(1000, 990, 980, 970, 1000, 985, 970, 955))
#' r <- DemBas_proyecta_componentes(pob, fec, sup, n_anios = 2,
#'                                  anio_inicial = 2000)
#' r$nacimientos
#' r$totales
#'
#' @export
DemBas_proyecta_componentes <- function(poblacion, fecundidad, supervivencia,
                                        migracion_neta = NULL, n_anios = 5,
                                        paso = 1, prop_mujeres = 0.4878,
                                        anio_inicial = NULL) {
  norm_sexo <- function(x) {
    x <- as.character(x)
    out <- ifelse(x %in% c("Mujer", "F", "Femenino", "Female"), "Mujer",
           ifelse(x %in% c("Hombre", "M", "Masculino", "Male"), "Hombre", NA_character_))
    if (anyNA(out)) stop("sexo debe ser Mujer/Hombre (o F/M)")
    out
  }
  poblacion$sexo <- norm_sexo(poblacion$sexo)
  supervivencia$sexo <- norm_sexo(supervivencia$sexo)
  if (!is.null(migracion_neta)) migracion_neta$sexo <- norm_sexo(migracion_neta$sexo)
  if (n_anios < 1 || n_anios %% paso != 0)
    stop("`n_anios` debe ser un multiplo entero de `paso`")
  if (prop_mujeres <= 0 || prop_mujeres >= 1)
    stop("`prop_mujeres` debe estar entre 0 y 1")
  edades <- sort(unique(poblacion$edad))
  if (length(edades) < 2 || any(diff(edades) != paso))
    stop("Las edades de `poblacion` deben ser grupos consecutivos de tamano `paso`")
  if (!all(c("Mujer", "Hombre") %in% poblacion$sexo))
    stop("`poblacion` debe contener ambos sexos")

  ratio_sup <- function(edad, sexo) {
    lx <- supervivencia$lx[supervivencia$edad == edad & supervivencia$sexo == sexo]
    lx2 <- supervivencia$lx[supervivencia$edad == edad + paso & supervivencia$sexo == sexo]
    if (edad == max(edades)) return(1)
    if (length(lx) != 1 || length(lx2) != 1)
      stop("Falta `lx` para edad ", edad, " (", sexo, ") en supervivencia")
    lx2 / lx
  }
  mig_valor <- function(edad, sexo) {
    if (is.null(migracion_neta)) return(0)
    v <- migracion_neta$valor[migracion_neta$edad == edad & migracion_neta$sexo == sexo]
    if (length(v) == 0) 0 else sum(v)
  }
  fec_tasa <- function(edad) {
    v <- fecundidad$tasa[fecundidad$edad == edad]
    if (length(v) == 0) 0 else v[1]
  }

  pop <- poblacion
  registros <- list()
  nac_regs <- list()
  tot_regs <- list()
  anio_of <- function(paso_idx) {
    if (!is.null(anio_inicial)) anio_inicial + paso_idx * paso else paso_idx * paso
  }
  if (!is.null(anio_inicial)) {
    registros[[1]] <- data.frame(anio = anio_inicial, pop)
    tot_regs[[1]] <- data.frame(anio = anio_inicial,
                                poblacion_total = sum(pop$poblacion))
  }
  n_pasos <- n_anios / paso
  for (s in seq_len(n_pasos)) {
    fem <- pop$poblacion[pop$sexo == "Mujer"]
    ed_fem <- pop$edad[pop$sexo == "Mujer"]
    nac <- sum(vapply(ed_fem, fec_tasa, numeric(1)) * fem)
    nueva <- data.frame(edad = numeric(), sexo = character(), poblacion = numeric())
    for (sx in c("Mujer", "Hombre")) {
      sub <- pop[pop$sexo == sx, ]
      for (i in seq_len(nrow(sub))) {
        e <- sub$edad[i]
        dest <- if (e == max(edades)) e else e + paso
        val <- sub$poblacion[i] * ratio_sup(e, sx) + mig_valor(dest, sx)
        idx <- which(nueva$edad == dest & nueva$sexo == sx)
        if (length(idx) == 0) {
          nueva <- rbind(nueva, data.frame(edad = dest, sexo = sx,
                                           poblacion = val, stringsAsFactors = FALSE))
        } else {
          nueva$poblacion[idx] <- nueva$poblacion[idx] + val
        }
      }
      prop <- if (sx == "Mujer") prop_mujeres else 1 - prop_mujeres
      idx0 <- which(nueva$edad == min(edades) & nueva$sexo == sx)
      nac_sx <- nac * prop + mig_valor(min(edades), sx)
      if (length(idx0) == 0) {
        nueva <- rbind(nueva, data.frame(edad = min(edades), sexo = sx,
                                         poblacion = nac_sx, stringsAsFactors = FALSE))
      } else {
        nueva$poblacion[idx0] <- nueva$poblacion[idx0] + nac_sx
      }
    }
    pop <- nueva[order(nueva$sexo, nueva$edad), ]
    registros[[length(registros) + 1]] <- data.frame(anio = anio_of(s), pop)
    nac_regs[[length(nac_regs) + 1]] <- data.frame(anio = anio_of(s), nacimientos = nac)
    tot_regs[[length(tot_regs) + 1]] <- data.frame(anio = anio_of(s),
                                                   poblacion_total = sum(pop$poblacion))
  }
  list(
    proyeccion = do.call(rbind, registros),
    nacimientos = do.call(rbind, nac_regs),
    totales = do.call(rbind, tot_regs))
}
