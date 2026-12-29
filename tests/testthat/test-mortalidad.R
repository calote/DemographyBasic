test_that("DemBas_qx_intervalo cubre los tres metodos", {
  expect_equal(DemBas_qx_intervalo(0.002, 4), 0.008 / 1.006)
  expect_equal(DemBas_qx_intervalo(0.002, 4, "lineal"), 0.016 / 2.008)
  expect_equal(DemBas_qx_intervalo(0.002, 4, "binomial"), 1 - 0.998^4)
  expect_length(DemBas_qx_intervalo(c(0.001, 0.002), 5), 2)
  expect_error(DemBas_qx_intervalo(-1, 4))
})

test_that("DemBas_edad_mediana_defuncion interpola la mitad de la raiz", {
  expect_equal(DemBas_edad_mediana_defuncion(c(0, 80, 90), c(100, 60, 40)), 85)
  expect_error(DemBas_edad_mediana_defuncion(c(0, 80), c(100, 60)), "mitad")
  expect_error(DemBas_edad_mediana_defuncion(c(0, 80), c(100, 120)))
})
