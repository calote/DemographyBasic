test_that("TasaBruta_t: eventos por 1000 con poblacion media", {
  expect_equal(DemBas_dem_TasaBruta_t(1500, 101000), 14.85149, tolerance = 1e-5)
  expect_equal(DemBas_dem_TasaBruta_t(900, 101000), 8.91089, tolerance = 1e-5)
})

test_that("TasaGeneral_t", {
  expect_equal(DemBas_dem_TasaGeneral_t(350000, 13000000), 26.92308, tolerance = 1e-5)
})

test_that("TasaEspecifica_t por edad y validacion de longitud", {
  expect_equal(
    DemBas_dem_TasaEspecifica_t(c(100, 180, 320), c(50000, 30000, 4000)),
    c(2, 6, 80)
  )
  expect_error(DemBas_dem_TasaEspecifica_t(c(1, 2), 1000))
})

test_that("ISinteticoCoyuntural_t con tasas quinquenales por 1", {
  tef <- c(10, 70, 110, 90, 40, 10, 2) / 1000
  expect_equal(DemBas_dem_ISinteticoCoyuntural_t(tef, amplitud_intEdad = 5), 1.66)
})

test_that("EdadMedia_t: regresion del bug del factor 1000", {
  tef_por1000 <- c(10, 70, 110, 90, 40, 10, 2)
  marcas <- 17.5 + 5 * 0:6
  esperado <- 29.27711
  expect_equal(DemBas_dem_EdadMedia_t(tef_por1000, marcas), esperado, tolerance = 1e-6)
  expect_equal(DemBas_dem_EdadMedia_t(tef_por1000 / 1000, marcas), esperado, tolerance = 1e-6)
  expect_error(DemBas_dem_EdadMedia_t(c(1, 2), 20))
  expect_error(DemBas_dem_EdadMedia_t(c(0, 0), c(20, 30)))
})

test_that("generaciones (single y vectorizada)", {
  expect_equal(DemBas_generaciones("29", 2002), "1973-")
  expect_equal(
    unname(DemBas_v_generaciones(c("25-29", "30-34"), 2002)),
    c("1973-1977", "1968-1972")
  )
})

test_that("codigos CCAA: mayusculas conserva, minusculas convierte a SIANE", {
  expect_equal(DemBas_extrae_codigo_CCAA("01 Andalucía"), "01")
  expect_equal(unname(DemBas_extrae_codigo_ccaa("01 Andalucía", ConvierteCodSIANE = FALSE)), "01")
  expect_equal(unname(DemBas_extrae_codigo_ccaa("01 Andalucía", ConvierteCodSIANE = TRUE)), 61)
})
