test_that("tablavida_abreviada: propiedades estructurales (mx España 2003)", {
  mx0 <- 1733 / 441881
  mx <- c(mx0, 0.00027, 0.00013, 0.00016, 0.00043, 0.00057, 0.00059, 0.00081,
          0.00115, 0.00174, 0.00258, 0.00376, 0.00569, 0.00818, 0.01346,
          0.02206, 0.03844, 0.06981, 0.12872, 0.21674, 0.31705, 0.48258)
  tb <- DemBas_tablavida_abreviada(mx, redondeo = FALSE)
  # lx estrictamente decreciente y la poblacion ficticia se agota en el grupo abierto
  expect_true(all(diff(tb$lx) < 0))
  expect_equal(sum(tb$ndx), 100000, tolerance = 1e-6)
  # npx + nqx = 1 en todos los grupos
  expect_equal(tb$npx + tb$nqx, rep(1, nrow(tb)), tolerance = 1e-10)
  # esperanza de vida inicial finita y mayor que en el grupo abierto final
  expect_true(is.finite(tb$ex[1]) && tb$ex[1] > tail(tb$ex, 1))
  # valor dorado del ejemplo documentado
  expect_equal(tb$ex[1], 79.59151, tolerance = 1e-5)
  expect_equal(tb$lx[1], 100000)
})
