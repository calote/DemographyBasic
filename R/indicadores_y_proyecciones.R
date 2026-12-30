# Funciones nuevas provisionales para DemographyBasic
# Propuestas de funciones utiles en Demografia

# ============================================================================
# 1. DemBas_indicadores_estructura
# ============================================================================
#' Calcula indicadores estructurales de una poblacion
#'
#' @param datos Data frame con columnas: edad, sexo, poblacion
#' @param grupos_edad Vector con limites de grupos de edad (ej: c(0,15,65,Inf))
#' @details
#' Calcula:
#' - Ratio de dependencia (jovenes y ancianos)
#' - Indice de envejecimiento
#' - Razon de masculinidad
#' - % poblacion por grandes grupos
#'
#' @return Data frame con indicadores
#' @export
DemBas_indicadores_estructura <- function(datos, grupos_edad = c(0, 15, 65, Inf)) {
  
  # Validar entrada
  if (!all(c("edad", "sexo", "poblacion") %in% names(datos))) {
    stop("datos debe tener columnas: edad, sexo, poblacion")
  }
  
  # Poblacion total
  pob_total <- sum(datos$poblacion, na.rm = TRUE)
  
  # Hombres y mujeres
  pob_hombres <- sum(datos$poblacion[datos$sexo == "Hombre"], na.rm = TRUE)
  pob_mujeres <- sum(datos$poblacion[datos$sexo == "Mujer"], na.rm = TRUE)
  
  # Grupos de edad
  grupos <- cut(datos$edad, breaks = grupos_edad, right = FALSE)
  datos$grupo <- grupos
  
  pob_0_14 <- sum(datos$poblacion[datos$edad < 15], na.rm = TRUE)
  pob_15_64 <- sum(datos$poblacion[datos$edad >= 15 & datos$edad < 65], na.rm = TRUE)
  pob_65_mas <- sum(datos$poblacion[datos$edad >= 65], na.rm = TRUE)
  
  # Calculo de indicadores
  ratio_dep_jov <- ifelse(pob_15_64 > 0, (pob_0_14 / pob_15_64) * 100, NA)
  ratio_dep_anc <- ifelse(pob_15_64 > 0, (pob_65_mas / pob_15_64) * 100, NA)
  ratio_dep_total <- ratio_dep_jov + ratio_dep_anc
  indice_envejecimiento <- ifelse(pob_0_14 > 0, (pob_65_mas / pob_0_14) * 100, NA)
  razon_masculinidad <- ifelse(pob_mujeres > 0, (pob_hombres / pob_mujeres) * 100, NA)
  
  # Porcentajes por grupo
  pct_0_14 <- (pob_0_14 / pob_total) * 100
  pct_15_64 <- (pob_15_64 / pob_total) * 100
  pct_65_mas <- (pob_65_mas / pob_total) * 100
  
  # Retornar data frame
  resultado <- data.frame(
    Indicador = c("Poblaci\u00f3n total", "Poblaci\u00f3n 0-14", "Poblaci\u00f3n 15-64", "Poblaci\u00f3n 65+",
                  "% 0-14", "% 15-64", "% 65+",
                  "Raz\u00f3n de masculinidad", "Ratio dependencia j\u00f3venes",
                  "Ratio dependencia ancianos", "Ratio dependencia total",
                  "\u00cdndice envejecimiento"),
    Valor = c(pob_total, pob_0_14, pob_15_64, pob_65_mas,
              pct_0_14, pct_15_64, pct_65_mas,
              razon_masculinidad, ratio_dep_jov, ratio_dep_anc,
              ratio_dep_total, indice_envejecimiento)
  )
  
  return(resultado)
}

# ============================================================================
# 2. DemBas_tfr
# ============================================================================
#' Calcula la Tasa Global de Fecundidad (TFR)
#'
#' @param datos Data frame con columnas: edad_mujer, nacimientos, pob_mujeres
#' @param intervalo_edad Amplitud del intervalo de edad (ej: 5 anos)
#'
#' @details
#' TFR = Sigma  (nacimientos_x / pob_mujeres_x) * intervalo_edad
#' Tambien retorna tasas especificas de fecundidad (ASFR)
#'
#' @return Lista con:
#' - tfr: Tasa Global de Fecundidad
#' - asfr: Data frame con tasas especificas de fecundidad
#' @export
DemBas_tfr <- function(datos, intervalo_edad = 5) {
  
  if (!all(c("edad_mujer", "nacimientos", "pob_mujeres") %in% names(datos))) {
    stop("datos debe tener columnas: edad_mujer, nacimientos, pob_mujeres")
  }
  
  # Calcular tasas especificas de fecundidad (por 1000 mujeres)
  datos$asfr <- (datos$nacimientos / datos$pob_mujeres) * 1000
  
  # TFR: suma de tasas * intervalo de edad / 1000
  tfr <- sum(datos$asfr, na.rm = TRUE) * intervalo_edad / 1000
  
  resultado <- list(
    tfr = tfr,
    asfr = datos[, c("edad_mujer", "nacimientos", "pob_mujeres", "asfr")]
  )
  
  return(resultado)
}

# ============================================================================
# 3. DemBas_indicadores_demograficos
# ============================================================================
#' Funcion "todo en uno": calcula indicadores demograficos completos
#'
#' @param datos Data frame con columnas: edad, sexo, poblacion, defunciones (opcional)
#' @param nacimientos Numero anual de nacimientos
#' @param l0 Raiz de la tabla de vida (defecto 100000)
#'
#' @details
#' Retorna un resumen con:
#' - Tasas brutas (natalidad, mortalidad)
#' - Crecimiento natural
#' - Indicadores estructurales
#' - Esperanza de vida (si hay defunciones)
#'
#' @return Data frame resumen
#' @export
DemBas_indicadores_demograficos <- function(datos, nacimientos = NA, l0 = 100000) {
  
  if (!all(c("edad", "sexo", "poblacion") %in% names(datos))) {
    stop("datos debe tener columnas: edad, sexo, poblacion")
  }
  
  pob_total <- sum(datos$poblacion, na.rm = TRUE)
  
  # Tasa bruta de natalidad (por 1000)
  tbn <- if (!is.na(nacimientos)) (nacimientos / pob_total) * 1000 else NA
  
  # Tasa bruta de mortalidad (si hay datos de defunciones)
  tbm <- NA
  if ("defunciones" %in% names(datos)) {
    total_defunciones <- sum(datos$defunciones, na.rm = TRUE)
    tbm <- (total_defunciones / pob_total) * 1000
  }
  
  # Crecimiento natural
  crecimiento_natural <- tbn - tbm
  
  # Indicadores estructurales
  indic_estruc <- DemBas_indicadores_estructura(datos)
  
  # Resumen simple
  resumen <- data.frame(
    Indicador = c("Poblaci\u00f3n total", "Tasa Bruta Natalidad (\u2030)", "Tasa Bruta Mortalidad (\u2030)", 
                  "Crecimiento Natural (\u2030)"),
    Valor = c(pob_total, tbn, tbm, crecimiento_natural)
  )
  
  resultado <- list(
    resumen = resumen,
    indicadores_estructura = indic_estruc
  )
  
  return(resultado)
}

# ============================================================================
# 4. DemBas_proyeccion_lineal
# ============================================================================
#' Proyecta poblacion con modelos de crecimiento simple
#'
#' @param datos Data frame inicial con columna `poblacion` (y opcionalmente
#'   `edad`, `sexo` y `ano`), o vector numerico con el total de poblacion.
#' @param anos_proyeccion Numero de anos a proyectar; admite valores
#'   fraccionarios (p. ej. `16,07` anos entre dos censos) o un vector de
#'   tiempos.
#' @param tasa_crecimiento Tasa de crecimiento anual (defecto 0.01 = 1 por ciento).
#' @param metodo `"geometrico"` (\eqn{P_0(1+r)^t}), `"exponencial"`
#'   (continuo, \eqn{P_0 e^{rt}}), `"lineal"` (aritmetico,
#'   \eqn{P_0(1+rt)}) o `"logistico"` (\eqn{K/(1+(K/P_0-1)e^{-rt})}).
#'   Nota: en versiones anteriores `"exponencial"` calculaba el modelo
#'   geometrico; ahora ese comportamiento esta en `"geometrico"`.
#' @param K Umbral maximo de poblacion (solo para `metodo = "logistico"`);
#'   debe ser mayor que la poblacion inicial.
#' @param t0 Ano u origen de la curva logistica (por defecto 0; el tiempo
#'   de la proyeccion se mide desde el origen de `datos`).
#' @param anio_inicial Opcional: ano calendario de `datos`, para etiquetar
#'   la columna `ano` de las proyecciones.
#'
#' @details
#' Proyeccion simple con tasa constante sin cambios en la estructura etaria.
#' Para proyecciones realistas, usar [DemBas_proyecta_componentes()].
#'
#' @return Lista con `datos_base`, `proyecciones` (data frame con la columna
#'   `ano` y una fila por tiempo proyectado), `metodo`, `tasa_crecimiento` y
#'   `anos`.
#'
#' @examples
#' DemBas_proyeccion_lineal(c(1000, 500), anos_proyeccion = 3,
#'                          tasa_crecimiento = 0.02, metodo = "geometrico")
#' DemBas_proyeccion_lineal(1000, anos_proyeccion = 3,
#'                          tasa_crecimiento = 0.02, metodo = "logistico", K = 5000)
#'
#' @export
DemBas_proyeccion_lineal <- function(datos, anos_proyeccion = 5,
                                     tasa_crecimiento = 0.01,
                                     metodo = c("exponencial", "geometrico",
                                                "lineal", "logistico"),
                                     K = NULL, t0 = 0, anio_inicial = NULL) {
  metodo <- match.arg(metodo)
  if (is.data.frame(datos)) {
    if (!"poblacion" %in% names(datos)) {
      stop("datos debe tener columna poblacion (o ser un vector numerico)")
    }
  } else if (!is.numeric(datos)) {
    stop("datos debe ser un data.frame con columna poblacion o un vector numerico")
  }
  if (metodo == "logistico") {
    if (is.null(K) || !is.numeric(K) || length(K) != 1L || !is.finite(K)) {
      stop("metodo = 'logistico' requiere un valor numerico K")
    }
  }
  if (length(anos_proyeccion) > 1L) {
    tiempos <- as.numeric(anos_proyeccion)
  } else if (!is.finite(anos_proyeccion) || anos_proyeccion < 0) {
    stop("anos_proyeccion debe ser un numero no negativo")
  } else if (anos_proyeccion == 0) {
    tiempos <- 0
  } else if (anos_proyeccion == floor(anos_proyeccion)) {
    tiempos <- seq_len(anos_proyeccion)
  } else {
    tiempos <- c(seq_len(floor(anos_proyeccion)), anos_proyeccion)
  }

  proyecciones <- lapply(tiempos, function(t) {
    datos_ano <- datos
    pob <- if (is.data.frame(datos)) datos$poblacion else datos
    nueva <- switch(metodo,
      lineal = pob * (1 + tasa_crecimiento * t),
      geometrico = pob * (1 + tasa_crecimiento)^t,
      exponencial = pob * exp(tasa_crecimiento * t),
      logistico = if (any(pob >= K)) {
        stop("K debe ser mayor que la poblacion inicial en el modelo logistico")
      } else {
        K / (1 + (K / pob - 1) * exp(-tasa_crecimiento * (t - t0)))
      }
    )
    if (is.data.frame(datos_ano)) datos_ano$poblacion <- nueva else
      datos_ano <- nueva
    if (is.data.frame(datos_ano)) {
      datos_ano$ano <- if (is.null(anio_inicial)) t else anio_inicial + t
    }
    datos_ano
  })
  proyecciones_df <- if (is.data.frame(datos)) {
    do.call(rbind, proyecciones)
  } else {
    data.frame(ano = if (is.null(anio_inicial)) tiempos else anio_inicial + tiempos,
               poblacion = unlist(proyecciones), row.names = NULL)
  }
  rownames(proyecciones_df) <- NULL

  list(
    datos_base = datos,
    proyecciones = proyecciones_df,
    metodo = metodo,
    tasa_crecimiento = tasa_crecimiento,
    anos = anos_proyeccion
  )
}

# ============================================================================
# 5. DemBas_decomposicion_arriaga
# ============================================================================
#' Descomposicion Arriaga de la diferencia en esperanza de vida
#'
#' @param tv1 Tabla de vida poblacion 1
#' @param tv2 Tabla de vida poblacion 2
#' @param grupos_edad Vector con limites de grupos de edad
#'
#' @details
#' Descompone la diferencia en esperanza de vida en contribuciones por grupo de edad.
#' Metodo Arriaga: separa efecto de mortalidad temprana y tardia.
#'
#' @return Data frame con descomposicion
#' @export
DemBas_decomposicion_arriaga <- function(tv1, tv2, grupos_edad = c(0, 1, 5, 15, 45, 65)) {
  
  if (!all(c("edad", "ex") %in% names(tv1)) || !all(c("edad", "ex") %in% names(tv2))) {
    stop("Tablas de vida deben tener columnas: edad, ex (y m\u00e1s)")
  }
  
  # Diferencia simple en ex
  tv1 <- tv1[order(tv1$edad), ]
  tv2 <- tv2[order(tv2$edad), ]
  
  e0_1 <- tv1$ex[tv1$edad == 0]
  e0_2 <- tv2$ex[tv2$edad == 0]
  dif_e0 <- e0_2 - e0_1
  
  # Contribucion por grupos (simplificado)
  grupos <- cut(tv1$edad, breaks = c(grupos_edad, Inf), right = FALSE)
  
  contribuciones <- data.frame(
    Grupo_Edad = levels(grupos),
    Contribucion = NA
  )
  
  for (i in seq_along(levels(grupos))) {
    grupo <- levels(grupos)[i]
    idx1 <- tv1$edad %in% as.numeric(strsplit(gsub("[\\[\\(\\)]", "", grupo), ",")[[1]])
    idx2 <- tv2$edad %in% as.numeric(strsplit(gsub("[\\[\\(\\)]", "", grupo), ",")[[1]])
    
    # Contribucion aproximada (simplificada)
    contrib <- mean(tv2$ex[idx2], na.rm = TRUE) - mean(tv1$ex[idx1], na.rm = TRUE)
    contribuciones$Contribucion[i] <- contrib
  }
  
  resultado <- data.frame(
    Diferencia_e0 = dif_e0,
    Metodo = "Arriaga (simplificado)",
    Contribuciones = list(contribuciones)
  )
  
  return(resultado)
}
