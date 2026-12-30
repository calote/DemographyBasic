# Tests del Tema 8: crecimiento de la poblacion
# Valores de referencia: inst/extdata/ejercicios-apuntes/tema-8.yml (E8.1, E8.2)

# Datos del Cuadro 1 (E8.1), populations al 1-1-2000 y flujos 2000-2003
P0_e81 <- 4098322
N_e81 <- c(33069, 34901, 37853, 41198)
D_e81 <- c(36509, 36724, 37316, 37760)
I_e81 <- c(3750, 9018, 14346, 20084)
E_e81 <- c(4650, 2819, 1663, 908)
P_e81 <- P0_e81 + cumsum(N_e81 - D_e81 + I_e81 - E_e81)  # 2001..2004
r2003 <- P_e81[4] / P_e81[3] - 1                          # 0,0055000781


test_that("DemBas_descomposicion_crecimiento reproduce E8.1 (apartado 1)", {
  res <- DemBas_descomposicion_crecimiento(
    N = N_e81, D = D_e81, I = I_e81, E = E_e81, anios = 2000:2003)

  expect_s3_class(res, "data.frame")
  expect_equal(names(res), c("anio", "N", "D", "I", "E", "CN", "SM", "CT"))
  expect_equal(res$anio, c("2000", "2001", "2002", "2003", "Total"))
  expect_equal(res$CN[1:4], c(-3440, -1823, 537, 3438))
  expect_equal(res$SM[1:4], c(-900, 6199, 12683, 19176))
  expect_equal(res$CT[1:4], c(-4340, 4376, 13220, 22614))
  expect_equal(res$CN[5], -1288)
  expect_equal(res$SM[5], 37158)
  expect_equal(res$CT[5], 35870)
  expect_equal(c(res$N[5], res$D[5], res$I[5], res$E[5]),
               c(147021, 148309, 47198, 10040))
  # P(1-1-2004) = P0 + CT total
  expect_equal(P0_e81 + res$CT[5], 4134192)
})

test_that("DemBas_descomposicion_crecimiento acepta escalares y valida entradas", {
  unico <- DemBas_descomposicion_crecimiento(N = 41198, D = 37760,
                                             I = 20084, E = 908)
  expect_equal(nrow(unico), 1L)
  expect_equal(unico$CT, 22614)

  con_total <- DemBas_descomposicion_crecimiento(N = 41198, D = 37760,
                                                 I = 20084, E = 908,
                                                 anios = 2003)
  expect_equal(con_total$anio, c("2003", "Total"))
  expect_equal(con_total$CT, c(22614, 22614))

  # Reciclado de escalares con series
  reciclado <- DemBas_descomposicion_crecimiento(
    N = N_e81, D = D_e81, I = 20084, E = 908)
  expect_equal(nrow(reciclado), 5L)
  expect_equal(reciclado$SM[1:4], rep(19176, 4))

  expect_error(DemBas_descomposicion_crecimiento(1:3, 1:2, 1, 1))
  expect_error(DemBas_descomposicion_crecimiento("a", 1, 1, 1))
  expect_error(DemBas_descomposicion_crecimiento(1, 1, 1, 1, anios = 2000:2002))
})


test_that("DemBas_ecuacion_compensatoria reproduce E8.2 (apartado 2)", {
  res <- DemBas_ecuacion_compensatoria(
    P0 = 1902093, N = 663910, D = 96018, SM = 50000, P_censo = 2389939)

  expect_equal(names(res), c("P_calculada", "contraste", "subenumeracion_pct"))
  expect_equal(res$P_calculada, 2519985)
  expect_equal(res$contraste, -130046)
  expect_equal(res$subenumeracion_pct, 130046 / 2519985 * 100, tolerance = 1e-10)
  expect_equal(res$subenumeracion_pct, 5.160586, tolerance = 1e-5)

  # Equivalencia usando I y E en lugar de SM (E = 0)
  res_ie <- DemBas_ecuacion_compensatoria(
    P0 = 1902093, N = 663910, D = 96018, I = 50000, E = 0, P_censo = 2389939)
  expect_equal(res_ie, res)

  # Sin dato censal
  sin_censo <- DemBas_ecuacion_compensatoria(
    P0 = 1902093, N = 663910, D = 96018, SM = 50000)
  expect_equal(sin_censo$P_calculada, 2519985)
  expect_true(is.na(sin_censo$contraste))
  expect_true(is.na(sin_censo$subenumeracion_pct))

  expect_error(DemBas_ecuacion_compensatoria(100, SM = 5, I = 8))
  expect_error(DemBas_ecuacion_compensatoria(100, SM = 5, E = 3))
  expect_error(DemBas_ecuacion_compensatoria(c(100, 200)))
})


test_that("DemBas_tasa_crecimiento invierte los tres modelos (E8.1 y E8.2)", {
  # E8.2 apartado 3: censos 1984 y 2000, n = 16,07 anos
  P84 <- 2416809
  P00 <- 3810179
  n <- 16.07
  expect_equal(DemBas_tasa_crecimiento(P00, P84, n, "aditivo"),
               1393370 / (P84 * n), tolerance = 1e-12)
  expect_equal(DemBas_tasa_crecimiento(P00, P84, n, "aditivo"),
               0.03587635, tolerance = 1e-7)
  expect_equal(DemBas_tasa_crecimiento(P00, P84, n, "geometrico"),
               0.02873287, tolerance = 1e-7)
  expect_equal(DemBas_tasa_crecimiento(P00, P84, n, "exponencial"),
               0.02832782, tolerance = 1e-7)
  # Relacion exacta entre tasas geometrica y exponencial
  expect_equal(log(1 + DemBas_tasa_crecimiento(P00, P84, n, "geometrico")),
               DemBas_tasa_crecimiento(P00, P84, n, "exponencial"),
               tolerance = 1e-12)

  # E8.1 apartado 3: tasa anual acumulativa 2000-2004
  expect_equal(DemBas_tasa_crecimiento(P_e81[4], P0_e81, n = 4, "geometrico"),
               (P_e81[4] / P0_e81)^(1 / 4) - 1, tolerance = 1e-12)
  expect_equal(round(DemBas_tasa_crecimiento(P_e81[4], P0_e81, n = 4,
                                             "geometrico"), 6), 0.002181)
  # E8.1 apartado 4: tasa experimentada en 2003
  expect_equal(DemBas_tasa_crecimiento(P_e81[4], P_e81[3], n = 1, "geometrico"),
               r2003, tolerance = 1e-12)
  expect_equal(DemBas_tasa_crecimiento(P_e81[4], P_e81[3], n = 1, "aditivo"),
               r2003, tolerance = 1e-12)

  # Vectorial en P1 / P0 (con n escalar)
  v <- DemBas_tasa_crecimiento(c(P_e81[4], P00), c(P0_e81, P84),
                               n = 1, metodo = "exponencial")
  expect_length(v, 2L)
  expect_equal(v, c(log(P_e81[4] / P0_e81), log(P00 / P84)))

  expect_error(DemBas_tasa_crecimiento(100, 0))
  expect_error(DemBas_tasa_crecimiento(100, 100, n = 0))
  expect_error(DemBas_tasa_crecimiento(c(100, 200), c(100, 200, 300)))
})


test_that("DemBas_tiempo_duplicacion reproduce E8.2 (apartado 4.a)", {
  expect_equal(DemBas_tiempo_duplicacion(0.036, "aditivo"),
               1 / 0.036, tolerance = 1e-10)
  expect_equal(DemBas_tiempo_duplicacion(0.029, "geometrico"),
               log(2) / log(1.029), tolerance = 1e-10)
  expect_equal(DemBas_tiempo_duplicacion(0.028, "exponencial"),
               log(2) / 0.028, tolerance = 1e-10)
  expect_equal(DemBas_tiempo_duplicacion(0.029, "geometrico"),
               24.24655, tolerance = 1e-4)

  # Con las tasas exactas del apartado 3, geometrico y exponencial coinciden
  P84 <- 2416809; P00 <- 3810179; n <- 16.07
  rg <- (P00 / P84)^(1 / n) - 1
  re <- log(P00 / P84) / n
  expect_equal(DemBas_tiempo_duplicacion(rg, "geometrico"), 24.46878,
               tolerance = 1e-4)
  expect_equal(DemBas_tiempo_duplicacion(rg, "geometrico"),
               DemBas_tiempo_duplicacion(re, "exponencial"),
               tolerance = 1e-10)

  # Vectorial
  expect_equal(DemBas_tiempo_duplicacion(c(0.036, 0.028), "aditivo"),
               c(27.77778, 35.71429), tolerance = 1e-4)

  expect_error(DemBas_tiempo_duplicacion(0))
  expect_error(DemBas_tiempo_duplicacion(-0.01))
  expect_error(DemBas_tiempo_duplicacion(numeric(0)))
})


test_that("DemBas_proyeccion_tasas_brutas reproduce E8.1 (apartado 5)", {
  tbn <- N_e81[4] / P_e81[3] * 1000   # 10,0200 por mil
  tbm <- D_e81[4] / P_e81[3] * 1000   # 9,1838 por mil
  sm <- (I_e81[4] - E_e81[4]) / P_e81[3] * 1000  # 4,6639 por mil
  r <- (tbn - tbm + sm) / 1000
  expect_equal(r, r2003, tolerance = 1e-12)

  res <- DemBas_proyeccion_tasas_brutas(
    P0 = P_e81[4], TBN = tbn, TBM = tbm, sm = sm, anos = 5,
    base = "anual", por_mil = TRUE)

  expect_s3_class(res, "data.frame")
  expect_equal(names(res), c("ano", "poblacion", "tasa"))
  expect_equal(res$ano, 0:5)
  expect_equal(res$poblacion[1], 4134192)
  expect_equal(res$poblacion[2], 4156930, tolerance = 1)
  expect_equal(res$poblacion[6], 4249141, tolerance = 1)
  expect_equal(res$tasa, rep(tbn - tbm + sm, 6), tolerance = 1e-10)
  # El factor compuesto anual coincide con el modelo geometrico
  expect_equal(res$poblacion[6], P_e81[4] * (1 + r2003)^5, tolerance = 1e-6)

  # base = "inicial" aplica la formula cerrada P0*(1+r)^t: coincide con
  # la iteracion anual (ambas son crecimiento compuesto)
  res_ini <- DemBas_proyeccion_tasas_brutas(
    P0 = P_e81[4], TBN = tbn, TBM = tbm, sm = sm, anos = 5, base = "inicial")
  expect_equal(res_ini$poblacion, res$poblacion, tolerance = 1e-6)
  expect_equal(res_ini$poblacion[6], 4249141, tolerance = 1)

  # por_mil = FALSE: mismas tasas expresadas como tanto por uno
  res_u <- DemBas_proyeccion_tasas_brutas(
    P0 = P_e81[4], TBN = tbn / 1000, TBM = tbm / 1000, sm = sm / 1000,
    anos = 5, por_mil = FALSE)
  expect_equal(res_u$tasa, rep(r, 6), tolerance = 1e-12)
  expect_equal(res_u$poblacion, res$poblacion, tolerance = 1e-6)

  expect_error(DemBas_proyeccion_tasas_brutas(P0 = -1))
  expect_error(DemBas_proyeccion_tasas_brutas(anos = 2.5))
  expect_error(DemBas_proyeccion_tasas_brutas(TBM = 2000, P0 = 100))
})


test_that("DemBas_proyecta_modelos reproduce E8.1 (apartado 4)", {
  P2004 <- P_e81[4]  # 4.134.192

  expect_equal(DemBas_proyecta_modelos(P2004, r2003, tiempo = 5,
                                       metodo = "aritmetico"),
               4247884, tolerance = 1)
  expect_equal(DemBas_proyecta_modelos(P2004, r2003, tiempo = 5,
                                       metodo = "geometrico"),
               4249141, tolerance = 1)
  expect_equal(DemBas_proyecta_modelos(P2004, r2003, tiempo = 5,
                                       metodo = "exponencial"),
               4249462, tolerance = 1)

  # Logístico: P(1990) = 4.000.000 = K/2, t = 19 anos hasta 2009
  expect_equal(DemBas_proyecta_modelos(4e6, r2003, metodo = "logistico",
                                       K = 8e6, t0 = 0, tiempo = 19),
               4208813, tolerance = 1)
  # En t = 0 todos los modelos devuelven P0
  for (m in c("aritmetico", "geometrico", "exponencial", "logistico")) {
    expect_equal(DemBas_proyecta_modelos(4e6, r2003, metodo = m,
                                         K = 8e6, tiempo = 0), 4e6)
  }
})

test_that("DemBas_proyecta_modelos reproduce E8.2 (apartados 4.b y 4.c)", {
  P84 <- 2416809
  ra <- 0.036; rg <- 0.029; re <- 0.028
  t90 <- 6.07; t10 <- 26.07

  # 30-6-1990 desde el censo de 1984
  expect_equal(DemBas_proyecta_modelos(P84, ra, tiempo = t90,
                                       metodo = "aritmetico"),
               2944930, tolerance = 1)
  expect_equal(DemBas_proyecta_modelos(P84, rg, tiempo = t90,
                                       metodo = "geometrico"),
               2874774, tolerance = 1)
  expect_equal(DemBas_proyecta_modelos(P84, re, tiempo = t90,
                                       metodo = "exponencial"),
               2864541, tolerance = 1)

  # 30-6-2010 desde el censo de 1984 (origen usado en Cuadro 6)
  expect_equal(DemBas_proyecta_modelos(P84, ra, tiempo = t10,
                                       metodo = "aritmetico"),
               4685033, tolerance = 1)
  expect_equal(DemBas_proyecta_modelos(P84, rg, tiempo = t10,
                                       metodo = "geometrico"),
               5092267, tolerance = 1)
  expect_equal(DemBas_proyecta_modelos(P84, re, tiempo = t10,
                                       metodo = "exponencial"),
               5014873, tolerance = 1)
})

test_that("DemBas_proyecta_modelos: forma de salida y validaciones", {
  tabla <- DemBas_proyecta_modelos(1000, 0.02, anos = 5, metodo = "geometrico")
  expect_s3_class(tabla, "data.frame")
  expect_equal(names(tabla), c("tiempo", "poblacion"))
  expect_equal(tabla$tiempo, 0:5)
  expect_equal(tabla$poblacion, 1000 * 1.02^(0:5))

  v <- DemBas_proyecta_modelos(1000, 0.02, metodo = "geometrico",
                               tiempo = c(0, 2.5, 10))
  expect_equal(v$tiempo, c(0, 2.5, 10))
  expect_equal(v$poblacion, 1000 * 1.02^c(0, 2.5, 10))
  expect_type(DemBas_proyecta_modelos(1000, 0.02, tiempo = 3,
                                      metodo = "exponencial"), "double")

  # Parametrizacion logistica: P(t0) = P0, con P(0) = P0 si t0 = 0
  logi <- DemBas_proyecta_modelos(1e6, 0.05, metodo = "logistico",
                                  K = 4e6, t0 = 2, tiempo = 0:10)
  expect_equal(logi$poblacion[3], 1e6)  # t = t0 = 2
  expect_equal(logi$poblacion,
               4e6 / (1 + exp(-0.05 * (0:10 - 2)) * (4e6 / 1e6 - 1)))
  expect_true(all(logi$poblacion < 4e6))
  logi0 <- DemBas_proyecta_modelos(1e6, 0.05, metodo = "logistico",
                                   K = 4e6, t0 = 0, tiempo = 0:10)
  expect_equal(logi0$poblacion[1], 1e6)
  expect_equal(logi0$poblacion[11],
               4e6 / (1 + exp(-0.05 * 10) * 3), tolerance = 1e-10)

  expect_error(DemBas_proyecta_modelos(1000, 0.02, metodo = "logistico"))
  expect_error(DemBas_proyecta_modelos(1000, 0.02, metodo = "logistico", K = 1000))
  expect_error(DemBas_proyecta_modelos(1000, 0.02, metodo = "logistico", K = 900))
  expect_error(DemBas_proyecta_modelos(1000, 0.02, tiempo = c(0, -1)))
  expect_error(DemBas_proyecta_modelos(1000, -1.5, metodo = "geometrico", tiempo = 1))
  expect_error(DemBas_proyecta_modelos(1000, -0.5, metodo = "aritmetico", tiempo = 3))
})
