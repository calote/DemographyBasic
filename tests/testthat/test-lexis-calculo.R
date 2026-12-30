## Tests de calculo a partir del diagrama de Lexis, con valores verificados
## de los ejercicios E2.1, E2.3, E2.4 (tema-2.yml), E3.7 (tema-3.yml),
## E4.2 (tema-4.yml) y E7.1, E7.3 (tema-7.yml) de los apuntes.


test_that("DemBas_balance_cohorte reproduce E2.1 (generacion 2002)", {
  r <- DemBas_balance_cohorte(stock0 = 50000, anio0 = 2003, edad0 = 0,
                              salidas = c(300, 60, 25))
  expect_s3_class(r, "data.frame")
  expect_named(r, c("paso", "anio", "edad", "stock", "anio_nacimiento"))
  expect_equal(r$paso, 0:3)
  expect_equal(r$stock, c(50000, 49700, 49640, 49615))
  expect_equal(r$anio, 2003:2006)
  expect_equal(r$edad, 0:3)
  expect_equal(r$anio_nacimiento, rep(2002, 4))
  expect_equal(r$stock,
               DemBas_balance_cohorte(50000, 2003, 0,
                                      c(300, 60, 25), entradas = 0)$stock)
})

test_that("DemBas_balance_cohorte reproduce E2.3 (generacion 1976)", {
  r <- DemBas_balance_cohorte(stock0 = 30000, anio0 = 2002, edad0 = 25,
                              salidas = c(600, 750, 900, 1000, 1200, 800))
  expect_equal(r$stock[1], 30000)
  expect_equal(r$stock[4], 27750)   # llegan a la edad exacta de 27 anos
  expect_equal(r$stock[7], 24750)   # 28 cumplidos a 1-1-2005
  expect_equal(unique(r$anio_nacimiento), 2002 - 25 - 1)
  expect_equal(r$anio_nacimiento, rep(1976, 7))
})

test_that("DemBas_balance_cohorte admite entradas y valida stocks negativos", {
  r <- DemBas_balance_cohorte(100, 2020, 30, salidas = c(10, 20),
                              entradas = c(5, 15))
  expect_equal(r$stock, c(100, 95, 90))
  expect_equal(DemBas_balance_cohorte(100, 2020, 30, c(10, 20),
                                      entradas = 5)$stock, c(100, 95, 80))
  expect_error(DemBas_balance_cohorte(100, 2020, 30, c(60, 60)),
               "stocks negativos")
  expect_warning(r_neg <- DemBas_balance_cohorte(
    100, 2020, 30, c(60, 60), allow_negative = TRUE), "stocks negativos")
  expect_equal(r_neg$stock, c(100, 40, -20))
  expect_error(DemBas_balance_cohorte(100, 2020, 30, c(1, 2),
                                      entradas = c(1, 2, 3)), "misma longitud")
  expect_error(DemBas_balance_cohorte(100, 2020, 30, c(1, -2)), "negativos")
})


test_that("DemBas_tasas_lexis reproduce E3.7 (m y p en 80 anos, 1999)", {
  d <- data.frame(anio = 1999, edad = 80,
                  def_sup_izq = 5950, def_inf_der = 5471,
                  pob_inicio = 191862, pob_fin = 191364)
  r <- DemBas_tasas_lexis(d)
  expect_s3_class(r, "tbl_df")
  expect_true(all(c("anio", "edad", "def_sup_izq", "def_inf_der",
                    "pob_inicio", "pob_fin", "D", "P_media", "m", "q", "p")
                  %in% names(r)))
  expect_equal(r$D, 11421)
  expect_equal(r$P_media, 191613)
  expect_equal(r$m, 59.6045153513, tolerance = 1e-8)
  expect_equal(r$q, 0.0578795734, tolerance = 1e-8)
  expect_equal(r$p, 0.9421204266, tolerance = 1e-8)
  r1 <- DemBas_tasas_lexis(d, por_mil = FALSE)
  expect_equal(r1$m, 0.0596045153513, tolerance = 1e-10)
  expect_equal(r1$q, r$q)
  expect_equal(r1$p, r$p)
})

test_that("DemBas_tasas_lexis funciona con varias celdas del Lexis (E3.7)", {
  d <- data.frame(
    anio    = c(1999, 1999, 1999, 2000, 2000, 2000),
    edad    = c(80, 81, 82, 80, 81, 82),
    sup_izq = c(5950, 5948, 6282, 5764, 5711, 5927),
    inf_der = c(5471, 5857, 5890, 6217, 5532, 5937),
    P0      = c(191862, 173100, 160019, 191364, 180055, 161262),
    P1      = c(191364, 180055, 161262, 201750, 180268, 168405))
  names(d)[3:4] <- c("def_sup_izq", "def_inf_der")
  d$pob_inicio <- d$P0; d$pob_fin <- d$P1
  r <- DemBas_tasas_lexis(d)
  expect_equal(r$D, c(11421, 11805, 12172, 11981, 11243, 11864))
  expect_equal(r$P_media[4], 196557)
  expect_equal(r$m[4], 1000 * 11981 / 196557, tolerance = 1e-9)
  expect_equal(r$p[4], 0.940848, tolerance = 1e-5)
  expect_equal(1 - r$q, r$p)
  expect_error(DemBas_tasas_lexis(d[, -3]), "debe tener columnas")
  expect_error(DemBas_tasas_lexis(transform(d, pob_inicio = 0, pob_fin = 0)),
               "positivo")
  expect_error(DemBas_tasas_lexis(transform(d, def_inf_der = -1)), "negativos")
})


test_that("DemBas_tasa_especifica_lexis: periodo-edad y cohorte-periodo (E4.2)", {
  ## E4.2 d) TEF periodo-edad de 26 anos en 2002
  d <- DemBas_tasa_especifica_lexis(9056, 8723, 355700, 366760,
                                    tipo = "periodo_edad")
  expect_equal(d, 49.2179497827, tolerance = 1e-8)
  ## E4.2 e) TEF cohorte-periodo de la G1970 en 2002
  e <- DemBas_tasa_especifica_lexis(16974, 17587, 343393, 352267,
                                    tipo = "cohorte_periodo")
  expect_equal(e, 99.3617571802, tolerance = 1e-8)
  ## Misma edad en ambas fechas frente a edades desplazadas: el tipo cambia el cociente
  expect_false(isTRUE(all.equal(d, e)))
})

test_that("DemBas_tasa_especifica_lexis: vectores, amplitud y validacion", {
  v <- DemBas_tasa_especifica_lexis(c(9056, 11266), c(8723, 12992),
                                    c(355700, 355496), c(366760, 366688),
                                    tipo = "periodo_edad")
  expect_length(v, 2)
  expect_equal(v[1], 49.2179497827, tolerance = 1e-8)
  expect_equal(v[2], (11266 + 12992) / mean(c(355496, 366688)) * 1000,
               tolerance = 1e-9)
  expect_equal(DemBas_tasa_especifica_lexis(
    9056, 8723, 355700, 366760, amplitud = 5), 5 * v[1], tolerance = 1e-9)
  ## cohorte_periodo con poblaciones vectoriales de longitudes iguales
  vc <- DemBas_tasa_especifica_lexis(c(16974, 17587), 0,
                                     c(343393, 343393), c(352267, 352267),
                                     tipo = "cohorte_periodo")
  expect_equal(vc, (16974 + 17587) / mean(c(2 * 343393, 2 * 352267)) * 1000,
               tolerance = 1e-9)
  expect_error(DemBas_tasa_especifica_lexis(c(1, 2), c(1, 2, 3), 100, 100),
               "Longitudes incompatibles")
  expect_error(DemBas_tasa_especifica_lexis(c(1, 2, 3), c(1, 2, 3),
                                            c(100, 200), c(100, 200),
                                            tipo = "periodo_edad"),
               "Longitudes incompatibles")
  expect_error(DemBas_tasa_especifica_lexis(1, 2, c(100, 200, 300),
                                            c(100, 200),
                                            tipo = "periodo_edad"),
               "Longitudes incompatibles")
  expect_error(DemBas_tasa_especifica_lexis(1, 2, c(100, 200), 100,
                                            tipo = "cohorte_periodo"),
               "misma longitud")
  expect_error(DemBas_tasa_especifica_lexis(1, 2, 0, 0), "positiva")
})


test_that("DemBas_tipo_observacion clasifica stocks, flujos y orientaciones (E2.1-E2.3)", {
  ## E2.1 b) flujo periodo-edad (cuadrado ACDB)
  q <- DemBas_tipo_observacion(periodo = 2001, edad = 75)
  expect_equal(q$tipo, "flujo")
  expect_equal(q$orientacion, "transversal")
  expect_match(q$geometria, "rectangulo")
  ## E2.1 a.4) stock a 1-1-2004 (segmento vertical)
  s <- DemBas_tipo_observacion(periodo = NULL, edad = 0,
                               fecha = as.Date("2004-01-01"))
  expect_equal(s$tipo, "stock")
  expect_equal(s$orientacion, "transversal")
  expect_match(s$geometria, "segmento vertical")
  ## E2.2 e) tres dimensiones: triangulo, analisis longitudinal
  t <- DemBas_tipo_observacion(periodo = 2002, edad = 75, cohorte = 1927)
  expect_equal(t$tipo, "flujo")
  expect_equal(t$orientacion, "longitudinal")
  expect_match(t$geometria, "triangulo")
  ## E2.2 c) cohorte-edad: paralelogramo de la banda G1926
  l <- DemBas_tipo_observacion(periodo = NULL, edad = 75, cohorte = 1926)
  expect_equal(l$orientacion, "longitudinal")
  expect_match(l$geometria, "paralelogramo")
  ## E2.2 d) cohorte-periodo: paralelogramo de la banda G1925
  cp <- DemBas_tipo_observacion(periodo = 2001, edad = NULL, cohorte = 1925)
  expect_equal(cp$orientacion, "cohorte-periodo")
  expect_match(cp$geometria, "paralelogramo")
  ## E2.3 flujo a edad exacta 27 de la G1976
  ee <- DemBas_tipo_observacion(2003, 27, 1976, edad_punto = TRUE)
  expect_equal(ee$tipo, "flujo")
  expect_match(ee$geometria, "segmento horizontal a edad exacta")
})

test_that("DemBas_tipo_observacion acepta vectores, logicos y etiquetas", {
  r <- DemBas_tipo_observacion(c(2001, NA, NA), c(75, 75, 75),
                               c(NA, 1926, NA),
                               fecha = c(NA, NA, as.Date("2002-01-01")))
  expect_equal(nrow(r), 3)
  expect_equal(r$tipo, c("flujo", "flujo", "stock"))
  expect_equal(r$orientacion, c("transversal", "longitudinal", "transversal"))
  expect_equal(DemBas_tipo_observacion(TRUE, TRUE, formato = "etiqueta"),
               "flujo / transversal")
  expect_equal(DemBas_tipo_observacion(NULL, NULL, NULL, TRUE,
                                       formato = "etiqueta"),
               "stock / transversal")
  expect_error(DemBas_tipo_observacion(c(2001, 2002, 2003), c(10, 11), NULL),
               "Longitudes incompatibles")
})


test_that("DemBas_tipo_cociente reproduce los cuatro tipos de E2.4", {
  expect_equal(
    DemBas_tipo_cociente(c("flujo", "stock", "stock", "flujo"),
                         c("semipoblacion", "stock", "stock",
                           "poblacion_expuesta"),
                         incluido = c(FALSE, TRUE, FALSE, TRUE),
                         temporal = c(TRUE, FALSE, FALSE, TRUE)),
    c("Tasa", "Proporci\u00f3n", "Raz\u00f3n", "Probabilidad"))
  expect_equal(DemBas_tipo_cociente("flujo", "poblacion_media"),
               "Tasa")
  expect_equal(DemBas_tipo_cociente("flujo", "stock",
                                    incluido = TRUE, temporal = TRUE),
               "Probabilidad")
  expect_equal(DemBas_tipo_cociente("flujo", "semipoblacion",
                                    temporal = FALSE),
               "Raz\u00f3n")
  expect_error(DemBas_tipo_cociente("suceso", "stock"), "num_tipo")
  expect_error(DemBas_tipo_cociente("stock", "otro"), "den_tipo")
})


test_that("DemBas_edad_fecha reproduce E7.1 (nacidos el 4-4-1972)", {
  cen <- DemBas_edad_fecha(1972, 2001, 4, 4, tipo = "censal",
                           fecha = as.Date("2001-11-01"))
  expect_equal(cen$edad_cumplida, 29)
  expect_equal(cen$edad_exacta, 29 + 211 / 365.2425, tolerance = 1e-9)
  expect_equal(as.character(cen$aniversario), "2001-04-04")
  expect_equal(as.numeric(as.Date("2001-11-01") - as.Date("2001-04-04")), 211)

  pad <- DemBas_edad_fecha(1972, 2002, 4, 4, tipo = "padron")
  expect_equal(pad$edad_cumplida, 29)
  expect_equal(pad$edad_exacta, 29 + 272 / 365.2425, tolerance = 1e-9)
  expect_equal(as.character(pad$aniversario), "2002-04-04")
  expect_equal(as.character(pad$fecha), "2002-01-01")

  ## El censo asigna la edad cumplida durante el ano aunque el cumpleanos
  ## caiga despues de la fecha censal
  tar <- DemBas_edad_fecha(1972, 2001, 12, 1, tipo = "censal",
                           fecha = "2001-11-01")
  expect_equal(tar$edad_cumplida, 29)
  expect_equal(tar$aniversario, as.Date("2001-12-01"))
})

test_that("DemBas_edad_fecha: vectores, lista y validaciones", {
  r <- DemBas_edad_fecha(c(1972, 1972), c(2001, 2002), mes = 4, dia = 4,
                         tipo = "padron")
  expect_equal(nrow(r), 2)
  expect_equal(r$edad_cumplida, c(28, 29))
  l <- DemBas_edad_fecha(1972, 2001, 4, 4, tipo = "censal",
                         fecha = "2001-11-01", formato = "lista")
  expect_true(is.list(l))
  expect_true(all(c("edad_cumplida", "edad_exacta", "aniversario")
                  %in% names(l)))
  expect_equal(l$edad_cumplida, 29)
  ## 29 de febrero en ano no bisiesto
  f29 <- DemBas_edad_fecha(2000, 2001, 2, 29, tipo = "padron")
  expect_equal(as.character(f29$aniversario), "2001-02-28")
  expect_error(DemBas_edad_fecha(1972, 2001, 13, 1), "mes")
  expect_error(DemBas_edad_fecha(c(1972, 1973), c(2001, 2002, 2003)),
               "Longitudes")
})


test_that("DemBas_variacion_grupo_65mas reproduce E7.3 (1998-2004)", {
  anios <- 1998:2004
  p65 <- c(6503770, 6739561, 6842142, 7037553, 7169435, 7276620, 7301009,
           7328239)
  entradas <- c(437983, 442653, 424920, 422814, 435384, 391614, 346414)
  def <- entradas + head(p65, -1) - p65[-1]
  r <- DemBas_variacion_grupo_65mas(anios, head(p65, -1), entradas,
                                    defunciones = def)
  expect_s3_class(r, "data.frame")
  expect_named(r, c("anio", "poblacion_esperada", "crecimiento",
                    "cohorte_65"))
  expect_equal(r$poblacion_esperada, p65[-1])
  expect_equal(r$crecimiento, diff(p65))
  expect_equal(r$cohorte_65, 1998:2004 - 65 - 1)
  expect_equal(tail(r$cohorte_65, 3), c(1936, 1937, 1938))
  expect_equal(DemBas_variacion_grupo_65mas(2005, 7301009, 304274)$cohorte_65,
               1939)
  expect_equal(tail(r$crecimiento, 2), c(24389, 27230))
  ## Sin defunciones ni saldo migratorio: crecimiento = entradas_65
  r0 <- DemBas_variacion_grupo_65mas(1998, 6503770, 437983)
  expect_equal(r0$poblacion_esperada, 6503770 + 437983)
  expect_equal(r0$crecimiento, 437983)
  expect_equal(r0$cohorte_65, 1932)
  ## Saldo migratorio negativo y reciclaje de escalares
  r1 <- DemBas_variacion_grupo_65mas(1998:1999, c(6503770, 6739561),
                                     c(437983, 442653),
                                     defunciones = 200000, saldo_mig = -1000)
  expect_equal(r1$crecimiento, c(437983 - 201000, 442653 - 201000))
  expect_error(DemBas_variacion_grupo_65mas(1998:1999, 6503770, 437983),
               "misma longitud")
  expect_error(DemBas_variacion_grupo_65mas(1998, 6503770, -1), "negativos")
})
