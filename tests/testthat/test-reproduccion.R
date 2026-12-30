# Valores de referencia de inst/extdata/ejercicios-apuntes/tema-4.yml
# (DemografiaApp): E4.1 (Espana, 1999) y E4.3 (Australia, 1996).

# E4.1: nacimientos por edad de la madre (Total, Varones, Mujeres)
n_tot_41 <- c(11198, 39084, 109707, 148163, 61726, 8878, 355)
n_fem_41 <- c(5338, 18909, 53405, 71612, 30117, 4368, 170)
pf_41 <- (c(1366633, 1639134, 1612553, 1619366, 1540727, 1390508, 1250044) +
            c(1310510, 1621207, 1657708, 1643294, 1586580, 1440426, 1257084)) / 2
tef_41 <- DemBas_dem_TasaEspecifica_t(n_tot_41, pf_41)
tef_f_41 <- DemBas_dem_TasaEspecifica_t(n_fem_41, pf_41)
v5Lx_41 <- c(496356, 495681, 494931, 493899, 492431, 490273, 487092)
isf_41 <- DemBas_dem_ISinteticoCoyuntural_t(tef_41 / 1000, 5)

# E4.3: Australia, 1996
n_tot_43 <- c(12509, 44837, 82782, 76435, 31864, 5113, 128)
n_fem_43 <- c(5988, 21807, 40278, 37227, 15359, 2470, 61)
muj_43 <- c(621542, 694273, 709746, 720453, 727555, 672182, 640985)
sup_43 <- c(0.99175, 0.98985, 0.98792, 0.98566, 0.98261, 0.97826, 0.97152)
tef_43 <- DemBas_dem_TasaEspecifica_t(n_tot_43, muj_43)
tef_f_43 <- DemBas_dem_TasaEspecifica_t(n_fem_43, muj_43)
isf_43 <- DemBas_dem_ISinteticoCoyuntural_t(tef_43 / 1000, 5)


test_that("SexRatioNacimiento_t: efectivos y tasas (E4.1 y E4.3)", {
  sr_41 <- 183919 / 379111
  expect_equal(DemBas_dem_SexRatioNacimiento_t(n_fem_41, n_tot_41),
               sr_41, tolerance = 1e-8)
  # El cociente de sumas de tasas pondera por poblacion femenina, no por
  # nacimientos: coincide con la sex ratio salvo por la variacion por edad.
  expect_equal(DemBas_dem_SexRatioNacimiento_t(
                 vTEFf_x_t = tef_f_41, vTEF_x_t = tef_41),
               0.4851191769, tolerance = 1e-8)

  sr_43 <- 123190 / 253668
  expect_equal(DemBas_dem_SexRatioNacimiento_t(n_fem_43, n_tot_43),
               sr_43, tolerance = 1e-8)
  expect_equal(DemBas_dem_SexRatioNacimiento_t(
                 vTEFf_x_t = tef_f_43, vTEF_x_t = tef_43),
               0.4855907273, tolerance = 1e-8)

  # Caso sintetico con sex ratio constante por edad: ambas vias son identicas
  expect_equal(DemBas_dem_SexRatioNacimiento_t(c(20, 40), c(40, 80)), 0.5)
  expect_equal(DemBas_dem_SexRatioNacimiento_t(
                 vTEFf_x_t = c(10, 20), vTEF_x_t = c(20, 40)), 0.5)
})

test_that("SexRatioNacimiento_t: validacion de argumentos y denominador", {
  expect_error(DemBas_dem_SexRatioNacimiento_t(c(1, 2), c(3, 4, 5)))
  expect_error(DemBas_dem_SexRatioNacimiento_t(
    vTEFf_x_t = c(1, 2), vTEF_x_t = c(3, 4, 5)))
  expect_error(DemBas_dem_SexRatioNacimiento_t(c(1, 2), c(0, 0)))
  expect_error(DemBas_dem_SexRatioNacimiento_t(
    vTEFf_x_t = c(0, 0), vTEF_x_t = c(0, 0)))
  expect_error(DemBas_dem_SexRatioNacimiento_t(c(1, 2)))
  expect_error(DemBas_dem_SexRatioNacimiento_t(vTEFf_x_t = c(1, 2)))
  expect_error(DemBas_dem_SexRatioNacimiento_t(vTEF_x_t = c(3, 4)))
})


test_that("TasaBrutaReproduccion_t: dos vias en E4.1 (TBR ~ 0,5732)", {
  sr_41 <- DemBas_dem_SexRatioNacimiento_t(n_fem_41, n_tot_41)
  expect_equal(DemBas_dem_TasaBrutaReproduccion_t(ISF = isf_41,
                                                  sex_ratio = sr_41),
               0.5731572, tolerance = 1e-5)
  expect_equal(DemBas_dem_TasaBrutaReproduccion_t(tef_f_41,
                                                  amplitud_intEdad = 5),
               0.5731417, tolerance = 1e-5)
})

test_that("TasaBrutaReproduccion_t: dos vias en E4.3 (TBR ~ 0,8718)", {
  sr_43 <- DemBas_dem_SexRatioNacimiento_t(n_fem_43, n_tot_43)
  expect_equal(DemBas_dem_TasaBrutaReproduccion_t(ISF = isf_43,
                                                  sex_ratio = sr_43),
               0.8718074, tolerance = 1e-5)
  expect_equal(DemBas_dem_TasaBrutaReproduccion_t(tef_f_43,
                                                  amplitud_intEdad = 5),
               0.8717284, tolerance = 1e-5)
})

test_that("TasaBrutaReproduccion_t: validacion de argumentos necesarios", {
  expect_error(DemBas_dem_TasaBrutaReproduccion_t(ISF = 1.8))
  expect_error(DemBas_dem_TasaBrutaReproduccion_t(sex_ratio = 0.485))
  expect_error(DemBas_dem_TasaBrutaReproduccion_t())
  expect_error(DemBas_dem_TasaBrutaReproduccion_t(c(10, 20),
                                                  amplitud_intEdad = 0))
  expect_error(DemBas_dem_TasaBrutaReproduccion_t(ISF = c(1, 2),
                                                  sex_ratio = 0.485))
})


test_that("TasaNetaReproduccion_t: E4.1 con v5Lx (TNR ~ 0,5664)", {
  expect_equal(DemBas_dem_TasaNetaReproduccion_t(tef_f_41,
                                                 v5Lx = v5Lx_41,
                                                 l0 = 100000),
               0.5663861, tolerance = 1e-5)
  # Via de probabilidades equivalente: p_x = 5Lx / (5 * l0)
  expect_equal(
    DemBas_dem_TasaNetaReproduccion_t(
      tef_f_41,
      vProbSupervivencia_x = v5Lx_41 / (5 * 100000),
      amplitud_intEdad = 5
    ),
    0.5663861, tolerance = 1e-5
  )
})

test_that("TasaNetaReproduccion_t: E4.3 con probabilidades (TNR ~ 0,8604)", {
  expect_equal(DemBas_dem_TasaNetaReproduccion_t(
                 tef_f_43, vProbSupervivencia_x = sup_43,
                 amplitud_intEdad = 5),
               0.8603558, tolerance = 1e-5)
})

test_that("TasaNetaReproduccion_t: validacion de longitudes y argumentos", {
  expect_error(DemBas_dem_TasaNetaReproduccion_t(c(10, 20, 30),
                                                 vProbSupervivencia_x = c(0.9, 0.8)))
  expect_error(DemBas_dem_TasaNetaReproduccion_t(c(10, 20, 30),
                                                 v5Lx = c(100, 200)))
  expect_error(DemBas_dem_TasaNetaReproduccion_t(
    c(10, 20), vProbSupervivencia_x = c(0.9, 0.8), v5Lx = c(100, 200)))
  expect_error(DemBas_dem_TasaNetaReproduccion_t(c(10, 20)))
  expect_error(DemBas_dem_TasaNetaReproduccion_t(
    c(10, 20), v5Lx = c(100, 200), l0 = 0))
  expect_error(DemBas_dem_TasaNetaReproduccion_t(
    c(10, 20), vProbSupervivencia_x = c(0.9, 0.8), amplitud_intEdad = -1))
})
