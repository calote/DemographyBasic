## Tests de R/migracion_indicadores.R con valores de los ejercicios
## E6.1-E6.5 de los apuntes (tema 6) y casos sinteticos.
## Los nombres de CC AA delCuadro 6 se normalizan a ASCII para mantener
## este fichero libre de caracteres no-ASCII en cadenas de codigo.

test_that("DemBas_saldo_migratorio reproduce E6.1 (cuatrienio y anual)", {
  P <- c(40499791, 41116842, 41837894, 42717064, 43197684)
  N <- c(397632, 406380, 418846, 441881, 453278)
  D <- c(360391, 360131, 368618, 384828, 370698)

  r4 <- DemBas_saldo_migratorio(P[1], P[5],
                                Nac = sum(N[1:4]), Def = sum(D[1:4]),
                                anios = 4)
  expect_type(r4, "list")
  expect_equal(r4$crecimiento_total, 2697893)
  expect_equal(r4$crecimiento_natural, 190771)
  expect_equal(r4$saldo, 2507122)
  expect_equal(r4$tasa_neta, 14.977292, tolerance = 1e-5)

  ra <- DemBas_saldo_migratorio(P[1:4], P[2:5], N[1:4], D[1:4])
  expect_equal(ra$saldo, c(579810, 674803, 828942, 423567))
  expect_equal(sum(ra$saldo), r4$saldo)
  expect_equal(round(ra$tasa_neta, 2), c(14.21, 16.27, 19.61, 9.86))
  expect_equal(ra$tasa_neta[1], 579810 / 40808316.5 * 1000)

  expect_error(DemBas_saldo_migratorio(100, 110, 5, 2, anios = 0))
  expect_error(DemBas_saldo_migratorio(c(100, 110), c(120, 130, 140), 5, 2))
  expect_error(DemBas_saldo_migratorio(100, 110, NA_real_, 2))
  expect_error(DemBas_saldo_migratorio(100, -100, 5, 2))
})

test_that("DemBas_indice_aloctonia reproduce E6.3 y es vectorial", {
  expect_equal(DemBas_indice_aloctonia(40847371, 2172201),
               5.317848, tolerance = 1e-5)
  expect_equal(round(DemBas_indice_aloctonia(40847371, 2172201), 2), 5.32)

  P <- c(123725, 132893, 121169)
  E <- c(24180, 15454, 9120)
  expect_equal(round(DemBas_indice_aloctonia(P, E), 2), c(19.54, 11.63, 7.53))
  expect_equal(DemBas_indice_aloctonia(40847371, 0), 0)

  expect_error(DemBas_indice_aloctonia(0, 10))
  expect_error(DemBas_indice_aloctonia(c(100, 200), c(10, 20, 30)))
  expect_error(DemBas_indice_aloctonia(100, -1))
  expect_error(DemBas_indice_aloctonia(NA_real_, 1))
})

test_that("DemBas_tasas_migracion_supervivencia reproduce E6.2", {
  P91 <- c(15379, 20770, 22428, 19771, 14549, 15415, 18171, 12046, 7064)
  P01 <- c(17200, 18576, 25470, 29563, 24385, 16934, 15969, 16234, 8620)
  Nac <- c(1359, 1448, 1384, 1358, 1413, 1426, 1454, 1471, 1588, 1773, 1740)
  Sx <- c(0.9956, 0.9980, 0.9949, 0.9914, 0.9843,
          0.9670, 0.9252, 0.8166, 0.3985)

  r <- DemBas_tasas_migracion_supervivencia(
    P91, P01, Nac, Sx, momentos = c(10/12, 10/12), anios = 10)
  expect_equal(r$nacimientos_ajustados, 15897.5)
  expect_equal(r$tabla$P_esp[1], 15897.5 * 0.9956)
  expect_equal(r$tabla$P_esp[9], (12046 + 7064) * 0.3985)
  expect_equal(r$tabla$SM[1], 1372.449, tolerance = 1e-4)
  expect_equal(r$tabla$SM[9], 1004.665, tolerance = 1e-4)
  expect_equal(r$tabla$tasa,
               c(8.293370, 19.011975, 20.786881, 28.189036, 22.304578,
                 18.201042, 10.878422, 8.112550, 7.246051),
               tolerance = 1e-5)
  expect_equal(unname(r$SM), r$tabla$SM)
  expect_equal(unname(r$tasa), r$tabla$tasa)

  # El momento por defecto (11/12 en el ultimo ano) anade 1740/12 nacimientos
  r_def <- DemBas_tasas_migracion_supervivencia(P91, P01, Nac, Sx)
  expect_equal(r_def$nacimientos_ajustados, 16042.5)

  expect_error(DemBas_tasas_migracion_supervivencia(P91, P01[-1], Nac, Sx))
  expect_error(DemBas_tasas_migracion_supervivencia(P91, P01, Nac[1:2], Sx))
  expect_error(DemBas_tasas_migracion_supervivencia(P91, P01, Nac, Sx,
                                                    momentos = c(1, 1.5)))
  expect_error(DemBas_tasas_migracion_supervivencia(P91, P01, Nac, Sx,
                                                    anios = 0))
})

## Cuadro 6 del tema 6 (matriz interautonomica 1991-2001), con las dos
## erratas tipograficas corregidas (803 y 2236) y el total de la columna
## Asturias reconstruido como colSums(M) + "En el extranjero" + "No aplicable".
e64_datos <- function() {
  ccaa <- c("Andalucia", "Aragon", "Asturias", "Balears (Illes)", "Canarias",
            "Cantabria", "Castilla y Leon", "Castilla-La Mancha", "Cataluna",
            "Comunidad Valenciana", "Extremadura", "Galicia", "Madrid",
            "Murcia", "Navarra", "Pais Vasco", "Rioja", "Ceuta", "Melilla")
  matriz_txt <- paste(
    "6223754 2655 1068 14435 11176 761 3656 5886 22782 17391 5071 2801 27220 6753 1439 1938 821 2985 1877",
    "2524 1029949 387 969 942 333 1782 1205 803 4603 505 677 4944 424 1956 761 849 110 72",
    "1726 419 954892 897 1792 1324 4806 557 1769 2032 432 3294 5595 309 291 673 257 42 42",
    "4129 406 241 663581 637 124 726 740 2605 2236 664 461 1884 513 119 246 90 36 55",
    "4261 481 427 615 1392409 296 1300 655 1476 1570 357 1521 3712 561 136 445 151 143 225",
    "779 316 969 378 756 460715 2049 290 891 817 130 618 2593 153 263 1511 259 18 28",
    "6116 3099 5266 2889 4069 3295 2135181 3343 7348 8307 3160 5407 34126 1220 1404 6732 1969 191 214",
    "5308 1253 364 1754 1065 236 2144 1437171 3235 12540 1660 713 23688 2551 229 432 218 135 66",
    "37306 10512 1201 7691 3364 924 6510 5402 5433886 14071 5318 6436 12163 4085 1469 1648 897 265 342",
    "8246 3068 676 3917 1837 340 2063 7715 8225 3481371 1032 1137 8695 6244 609 1018 345 157 121",
    "5885 618 239 2225 1001 256 2883 2664 3928 2124 893037 416 13179 390 331 1385 277 70 54",
    "3418 732 2327 2537 9553 593 3979 906 5658 2694 456 2379616 9620 814 486 2042 339 157 111",
    "79103 4228 3707 5110 7064 2863 22524 58537 9966 23739 10974 8529 4449195 5757 1694 3696 1213 402 377",
    "63 484 466 365 585 105 497 1597 1972 7125 352 466 3708 967546 141 189 132 69 124",
    "1176 1287 153 189 270 193 824 252 1105 734 279 397 1483 178 461355 2120 1096 37 15",
    "5942 1793 1511 1047 1780 8639 13243 1268 3353 5036 3556 4878 8529 707 5736 1849860 4400 79 78",
    "460 870 81 126 159 215 930 152 888 533 108 180 532 82 1586 1280 227550 4 8",
    "2094 129 14 119 215 13 96 124 373 297 85 72 585 127 27 28 23 54680 103",
    "2119 124 35 93 454 25 145 117 577 435 99 77 457 176 26 15 23 99 48929",
    collapse = "\n")
  M <- matrix(scan(text = matriz_txt, what = numeric(), quiet = TRUE),
              nrow = 19, byrow = TRUE, dimnames = list(ccaa, ccaa))
  Rt <- setNames(c(6354489, 1061070, 981149, 679493, 1410942, 473536,
                   2233336, 1500762, 5548540, 3536876, 931023, 2426088,
                   4648678, 990536, 473140, 1921444, 236174, 60201, 54018),
                 ccaa)
  Ct <- setNames(c(7225866, 1191636, 1056278, 837094, 1646928, 530942,
                   2427685, 1747363, 6304366, 4145087, 1051032, 2681025,
                   5394140, 1192462, 548166, 2065476, 274028, 71050, 65202),
                 ccaa)
  Nap <- setNames(c(871721, 105407, 71981, 91394, 191655, 43833,
                    196286, 192055, 617876, 422927, 115711, 211651,
                    545655, 144827, 54477, 172677, 24211, 10414, 10720),
                  ccaa)
  list(M = M, P91 = Rt, P01 = Ct, Exterior = Nap)
}

test_that("DemBas_indicadores_matriz_migracion reproduce E6.4", {
  d <- e64_datos()
  r <- DemBas_indicadores_matriz_migracion(
    d$M, P91 = d$P91, P01 = d$P01, Exterior = d$Exterior, anios = 10)
  expect_equal(r$territorios, rownames(d$M))
  expect_equal(nrow(r$indicadores), 19)
  expect_equal(nrow(r$corrientes), 19 * 18)

  # Apartado 1: flujos de las cuatro corrientes
  cr <- r$corrientes
  flujo <- function(o, ds) cr$M_ij[cr$origen == o & cr$destino == ds]
  expect_equal(flujo("Cataluna", "Balears (Illes)"), 7691)
  expect_equal(flujo("Castilla y Leon", "Madrid"), 34126)
  expect_equal(flujo("Madrid", "Castilla-La Mancha"), 58537)
  expect_equal(flujo("Pais Vasco", "Cantabria"), 8639)

  ind <- function(terr) r$indicadores[r$indicadores$territorio == terr, ]
  bal <- ind("Balears (Illes)")
  expect_equal(bal$E, 15912)
  expect_equal(bal$I, 82119)
  expect_equal(bal$SM, 66207)
  expect_equal(bal$prop_inmigracion, 9.810009, tolerance = 1e-5)
  expect_equal(bal$e, 1000 * (15912 / 10) / 679493)
  expect_equal(bal$i, 1000 * (82119 / 10) / 679493)
  expect_equal(bal$mb, 12.927844, tolerance = 1e-5)
  expect_equal(bal$mn, 8.731052, tolerance = 1e-5)
  expect_equal(bal$efectividad, 67.53680, tolerance = 1e-4)
  expect_equal(bal$indice_atraccion, bal$i / r$totales$i_total)
  expect_equal(bal$migracion_diferencial, bal$e / r$totales$e_total - 1)

  cyl <- ind("Castilla y Leon")
  expect_equal(cyl$E, 98155)
  expect_equal(cyl$I, 96218)
  expect_equal(cyl$SM, -1937)
  expect_equal(cyl$mb, 8.340361, tolerance = 1e-5)
  expect_equal(cyl$mn, -0.083115, tolerance = 1e-5)
  expect_equal(cyl$efectividad, 0.996538, tolerance = 1e-5)

  # Apartado 6: tasas parciales, de intercambio e indice de compensacion
  corr <- function(o, ds) cr[cr$origen == o & cr$destino == ds, ]
  a <- corr("Cataluna", "Balears (Illes)")
  expect_equal(a$mE, 1.246239, tolerance = 1e-4)
  expect_equal(a$mI, 9.187738, tolerance = 1e-4)
  expect_equal(a$TBI, 1.441722, tolerance = 1e-4)
  expect_equal(a$TNI, 0.712179, tolerance = 1e-4)
  expect_equal(a$IC, 0.493978, tolerance = 1e-4)

  b <- corr("Castilla y Leon", "Madrid")
  expect_equal(b$mE, 14.04581, tolerance = 1e-3)
  expect_equal(b$mI, 6.326495, tolerance = 1e-4)
  expect_equal(b$TBI, 7.242555, tolerance = 1e-4)
  expect_equal(b$TNI, 1.483286, tolerance = 1e-4)
  expect_equal(b$IC, 0.204801, tolerance = 1e-4)

  c1 <- corr("Madrid", "Castilla-La Mancha")
  expect_equal(c1$mI, 33.50019, tolerance = 1e-3)
  expect_equal(c1$TBI, 11.51368, tolerance = 1e-3)
  expect_equal(c1$TNI, 4.879785, tolerance = 1e-3)
  expect_equal(c1$IC, 0.423825, tolerance = 1e-3)

  p1 <- corr("Pais Vasco", "Cantabria")
  expect_equal(p1$mI, 16.27108, tolerance = 1e-3)
  expect_equal(p1$TBI, 3.909232, tolerance = 1e-3)
  expect_equal(p1$TNI, 2.745321, tolerance = 1e-3)
  expect_equal(p1$IC, 0.702266, tolerance = 1e-3)
})

test_that("DemBas_indicadores_matriz_migracion funciona en casos sinteticos", {
  M <- matrix(c(900, 20, 30,
                15, 800, 40,
                25, 35, 700), nrow = 3, byrow = TRUE,
              dimnames = list(c("A", "B", "C"), c("A", "B", "C")))
  r <- DemBas_indicadores_matriz_migracion(
    M, P91 = c(A = 1000, B = 900, C = 800),
    P01 = c(A = 940, B = 875, C = 785),
    Exterior = c(A = 10, B = 0, C = 5), anios = 1)
  expect_equal(r$indicadores$E, c(50, 55, 60))
  expect_equal(r$indicadores$I, c(30, 75, 80))
  expect_equal(r$indicadores$SM, c(-20, 20, 20))
  expect_equal(r$indicadores$efectividad,
               c(100 * 20 / 80, 100 * 20 / 130, 100 * 20 / 140))
  expect_equal(r$indicadores$mb, 1000 * c(80, 130, 140) / c(970, 887.5, 792.5))
  expect_equal(r$indicadores$mn, 1000 * c(-20, 20, 20) / c(970, 887.5, 792.5))
  expect_equal(r$indicadores$indice_atraccion,
               (r$indicadores$I / 185) / (r$indicadores$P91 / 2700))
  expect_equal(r$indicadores$migracion_diferencial,
               r$indicadores$e / (1000 * 165 / 2700) - 1)
  ab <- r$corrientes[r$corrientes$origen == "A" & r$corrientes$destino == "B", ]
  expect_equal(ab$M_ij, 20)
  expect_equal(ab$M_ji, 15)
  expect_equal(ab$mE, 1000 * 20 / (940 - 30 + 50))
  expect_equal(ab$mI, 1000 * 20 / 875)
  expect_equal(ab$TBI, 1000 * 35 / (875 + 940))
  expect_equal(ab$TNI, 1000 * 5 / (875 + 940))
  expect_equal(ab$IC, 5 / 35)

  # Sin P91/P01 solo se devuelven los indicadores basados en la matriz
  r0 <- DemBas_indicadores_matriz_migracion(M)
  expect_equal(r0$indicadores$E, c(50, 55, 60))
  expect_equal(r0$indicadores$I, c(40, 55, 70))
  expect_true(all(is.na(r0$indicadores$e)))
  expect_true(all(is.na(r0$indicadores$mb)))
  expect_null(r0$corrientes)

  # Solo P91: P01 se toma igual a P91
  r91 <- DemBas_indicadores_matriz_migracion(
    M, P91 = c(A = 1000, B = 900, C = 800), anios = 1)
  expect_equal(r91$indicadores$mb, 1000 * c(90, 110, 130) / c(1000, 900, 800))
  expect_equal(r91$indicadores$mn, 1000 * c(-10, 0, 10) / c(1000, 900, 800))

  expect_error(DemBas_indicadores_matriz_migracion(matrix(1:6, 2)))
  expect_error(DemBas_indicadores_matriz_migracion(matrix(1:4, 2)))
  expect_error(DemBas_indicadores_matriz_migracion(M, Exterior = c(X = 1, Y = 2, Z = 3)))
  expect_error(DemBas_indicadores_matriz_migracion(M, P91 = c(1, 2)))
  expect_error(DemBas_indicadores_matriz_migracion(M, anios = -1))
})

test_that("DemBas_tabla_migracion_abreviada reproduce E6.5", {
  nP <- c(1920886, 1903923, 2100711, 2460435, 3177556, 3491005, 3369483,
          3284570, 3020664, 2602822, 2425768, 2202650, 1838452, 2071821,
          1823131, 1410131, 841808, 446662, 203383)
  M <- c(17938, 22747, 18538, 21660, 46211, 69322, 56505, 42210, 27003,
         16055, 11152, 9123, 7992, 6970, 4318, 2947, 2095, 1197, 549)
  r <- DemBas_tabla_migracion_abreviada(nP, M, n = 5, l0 = 100000)
  expect_equal(nrow(r$tabla), 19)
  expect_equal(r$tabla$grupo[1], "0-4")
  expect_equal(r$tabla$m[1], 17938 / 1920886)
  expect_equal(r$tabla$n_ec[1], 5 * (17938 / 1920886) / (1 + 2.5 * 17938 / 1920886))
  expect_equal(r$tabla$Sx[1], 100000)
  expect_equal(r$tabla$nMx[1], 4562.679, tolerance = 1e-3)
  expect_equal(r$tabla$Sx[2], 95437.32, tolerance = 1e-2)
  expect_equal(r$tabla$nMx[6], 7239.983, tolerance = 1e-3)
  expect_equal(r$intensidad, 52.01755, tolerance = 1e-4)
  expect_equal(round(r$intensidad, 2), 52.02)
  expect_equal(r$edad_media, 29.43755, tolerance = 1e-4)
  expect_equal(round(r$edad_media, 2), 29.44)
  expect_null(r$grafico)

  rg <- DemBas_tabla_migracion_abreviada(nP, M, grafico = TRUE)
  expect_true(inherits(rg$grafico, "ggplot"))

  expect_error(DemBas_tabla_migracion_abreviada(nP[1:5], M))
  expect_error(DemBas_tabla_migracion_abreviada(nP, M, n = 0))
  expect_error(DemBas_tabla_migracion_abreviada(nP, M, l0 = 0))
  expect_error(DemBas_tabla_migracion_abreviada(nP, M, edades = 1:3))
})
