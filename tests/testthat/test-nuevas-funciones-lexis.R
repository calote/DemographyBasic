test_that("DemBas_lexis_valores reproduce el ejemplo de defunciones 2011", {
  testthat::skip_if_not_installed("LexisPlotR")
  testthat::skip_if_not_installed("patchwork")
  datos22 <- rbind(
    data.frame(panel = "Varones", anio = 2011, edad = 60:55,
               sup_izq = c(1049, 940, 992, 892, 857, 777),
               inf_der = c(1087, 1078, 973, 918, 927, 798)),
    data.frame(panel = "Mujeres", anio = 2011, edad = 60:55,
               sup_izq = c(422, 454, 410, 385, 395, 315),
               inf_der = c(488, 474, 402, 416, 399, 351)))
  fig <- DemBas_lexis_valores(datos22, aniosEje = c(2009, 2012.62),
                              edades = c(54, 63), cohortes = 1950:1956)
  expect_true(inherits(fig, "patchwork") || inherits(fig, "ggplot"))
  labs <- unlist(lapply(ggplot2::ggplot_build(fig[[1]])$data, function(d)
    if ("label" %in% names(d)) d$label))
  expect_true("1049" %in% labs)
  expect_true("G1956" %in% labs)
})

test_that("DemBas_lexis_valores: pasillo longitudinal y superficie no fallan", {
  testthat::skip_if_not_installed("LexisPlotR")
  testthat::skip_if_not_installed("patchwork")
  d <- data.frame(panel = "Varones", anio = 2011, edad = 58:55,
                  sup_izq = c(992, 892, 857, 777),
                  inf_der = c(973, 918, 927, 798))
  fig <- DemBas_lexis_valores(d, aniosEje = c(2009, 2012.62), edades = c(54, 63),
                              pasillo = "longitudinal", cohorte_resaltada = 1952)
  expect_true(inherits(fig, "ggplot"))
  fig2 <- DemBas_lexis_valores(d, aniosEje = c(2009, 2012.62), edades = c(54, 63),
                               superficie = c(2011, 2012, 55, 62))
  expect_true(inherits(fig2, "ggplot"))
})

test_that("DemBas_diagrama_ternario: coordenadas baricéntricas correctas", {
  datos <- data.frame(
    grupo = c("España", "Andalucía"),
    p_joven = c(0.15, 0.19), p_adulta = c(0.66, 0.63), p_mayor = c(0.19, 0.18))
  p <- DemBas_diagrama_ternario(datos)
  b <- ggplot2::ggplot_build(p)
  capa_pts <- b$data[[3]]  # triangulo, rejilla, puntos
  expect_equal(capa_pts$x[1], 0.66 + 0.5 * 0.15, tolerance = 1e-9)
  expect_equal(capa_pts$y[1], (sqrt(3) / 2) * 0.15, tolerance = 1e-9)
})

test_that("DemBas_matriz_migracion: saldos y efectividad", {
  m <- matrix(c(900, 20, 30,
                 15, 800, 40,
                 25, 35, 700), nrow = 3, byrow = TRUE,
              dimnames = list(c("A", "B", "C"), c("A", "B", "C")))
  r <- DemBas_matriz_migracion(m)
  expect_equal(r$saldos$emigrantes, c(50, 55, 60))
  expect_equal(r$saldos$inmigrantes, c(40, 55, 70))
  expect_equal(r$saldos$saldo_neto, c(-10, 0, 10))
  expect_equal(r$saldos$efectividad[1], 100 * 10 / 90, tolerance = 1e-9)
  expect_equal(r$totales$migraciones_interiores, 165)
  expect_true(inherits(r$grafico, "ggplot"))
})

test_that("DemBas_estandarizacion: directa e indirecta con valores conocidos", {
  d <- data.frame(
    edad = c("0-39", "40-64", "65 y mas"),
    pob_tipo = c(50000, 30000, 20000),
    tasa_tipo = c(0.001, 0.005, 0.040),
    pob_estudio = c(30000, 30000, 40000),
    tasa_estudio = c(0.0012, 0.006, 0.045))
  dir <- DemBas_estandarizacion(d, metodo = "directa", por_mil = TRUE)
  expect_equal(dir$defunciones_esperadas, 1140)
  expect_equal(dir$tasa_estandarizada, 11.4, tolerance = 1e-9)
  expect_equal(dir$indice_comparativo, 114, tolerance = 1e-9)
  ind <- DemBas_estandarizacion(d, metodo = "indirecta", por_mil = TRUE)
  expect_equal(ind$defunciones_esperadas, 1780)
  expect_equal(ind$smr, 2016 / 1780, tolerance = 1e-9)
  expect_equal(ind$tasa_estandarizada, (2016 / 1780) * 10, tolerance = 1e-9)
})

test_that("DemBas_proyecta_componentes: pasos anuales verificables a mano", {
  pob <- data.frame(
    edad = rep(0:2, 2),
    sexo = rep(c("Mujer", "Hombre"), each = 3),
    poblacion = c(100, 90, 80, 105, 95, 85))
  fec <- data.frame(edad = 0:2, tasa = c(0, 0.5, 0.2))
  sup <- data.frame(
    edad = rep(0:3, 2),
    sexo = rep(c("Mujer", "Hombre"), each = 4),
    lx = c(1000, 990, 980, 970, 1000, 985, 970, 955))
  r <- DemBas_proyecta_componentes(pob, fec, sup, n_anios = 2, paso = 1,
                                   prop_mujeres = 0.5, anio_inicial = 2000)
  expect_equal(r$nacimientos$nacimientos, c(61, 0.5 * 99 + 0.2 * (90 * 980 / 990 + 80)),
               tolerance = 1e-9)
  p2001 <- r$proyeccion[r$proyeccion$anio == 2001, ]
  expect_equal(p2001$poblacion[p2001$sexo == "Mujer" & p2001$edad == 2],
               90 * 980 / 990 + 80, tolerance = 1e-9)
  expect_equal(p2001$poblacion[p2001$sexo == "Hombre" & p2001$edad == 1],
               105 * 985 / 1000, tolerance = 1e-9)
})

test_that("DemBas_proyecta_componentes: paso quinquenal", {
  pob <- data.frame(
    edad = rep(c(0, 5, 10), 2),
    sexo = rep(c("Mujer", "Hombre"), each = 3),
    poblacion = c(100, 90, 80, 105, 95, 85))
  fec <- data.frame(edad = c(0, 5, 10), tasa = c(0, 0.5, 0))
  sup <- data.frame(
    edad = rep(c(0, 5, 10, 15), 2),
    sexo = rep(c("Mujer", "Hombre"), each = 4),
    lx = c(1000, 990, 980, 970, 1000, 985, 970, 955))
  r <- DemBas_proyecta_componentes(pob, fec, sup, n_anios = 5, paso = 5,
                                   prop_mujeres = 0.5, anio_inicial = 2000)
  expect_equal(r$nacimientos$nacimientos, 45)
  p2005 <- r$proyeccion[r$proyeccion$anio == 2005 & r$proyeccion$sexo == "Mujer", ]
  expect_equal(p2005$poblacion[p2005$edad == 5], 99, tolerance = 1e-9)
})

test_that("DemBas_lexis_ggplot2: esquema de Lexis con cohorte resaltada", {
  p <- DemBas_lexis_ggplot2(ano = 2024, cohorte = 1960)
  expect_true(inherits(p, "ggplot"))
  b <- ggplot2::ggplot_build(p)
  expect_true(length(b$data) >= 5)
  expect_equal(p$labels$title, "Diagrama de Lexis \u00b7 cohorte 1960")
})
