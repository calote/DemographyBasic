# Utilidades demograficas: valores de referencia de los ejercicios de los apuntes
# (E3.1, E3.2, E3.3, E3.4 j, E3.6, E7.6, E7.7 y E7.8)

test_that("DemBas_tasas_mortalidad_infantil reproduce E3.1 (2016 y serie 2010-2016)", {
  res <- DemBas_tasas_mortalidad_infantil(
    Nacimientos = 410583, Def_menos_1_mes = 772, Def_menos_1_anio = 1120,
    Def_totales = 410611, PobMedia = (46557008 + 46572132) / 2
  )
  expect_s3_class(res, "tbl_df")
  expect_equal(res$Neonatal, 1.8803, tolerance = 1e-4)
  expect_equal(res$Posneonatal, 0.8476, tolerance = 1e-4)
  expect_equal(res$Infantil, 2.7279, tolerance = 1e-3)
  expect_equal(res$Total, 8.8181, tolerance = 1e-3)
  expect_equal(res$Infantil, res$Neonatal + res$Posneonatal)

  # Serie completa del Cuadro de E3.1
  nac <- c(486575, 471999, 454648, 425715, 427595, 420290, 410583)
  def_tot <- c(382047, 387911, 402950, 390419, 395830, 422568, 410611)
  def_inf <- c(1553, 1505, 1404, 1164, 1232, 1139, 1120)
  def_neo <- c(1025, 1001, 960, 806, 901, 771, 772)
  pob <- c(47021031, 47190493, 47265321, 47129783, 46771341,
           46624382, 46557008, 46572132)
  serie <- DemBas_tasas_mortalidad_infantil(nac, def_neo, def_inf)
  expect_equal(nrow(serie), 7L)
  expect_equal(serie$Infantil, serie$Neonatal + serie$Posneonatal)
  expect_equal(serie$Neonatal[1], 2.1066, tolerance = 1e-4)
  expect_equal(serie$Infantil[7], 2.7279, tolerance = 1e-3)

  sin_mil <- DemBas_tasas_mortalidad_infantil(410583, 772, 1120,
                                              410611, 46564570,
                                              por_mil = FALSE)
  expect_equal(sin_mil$Infantil, res$Infantil / 1000)
  expect_equal(sin_mil$Total, res$Total / 1000)

  expect_error(DemBas_tasas_mortalidad_infantil(0, 772, 1120))
  expect_error(DemBas_tasas_mortalidad_infantil(410583, 1200, 1120))
  expect_error(DemBas_tasas_mortalidad_infantil(410583, 772, 1120, 410611))
  expect_error(DemBas_tasas_mortalidad_infantil(c(410583, 410583), 772, 1120))
})

test_that("DemBas_sobremortalidad reproduce E3.6 (sobremortalidad masculina)", {
  dat <- read.table(text = "
0 220124 206335 215948 203447 682 550
1 219379 207092 221681 207849 56 42
2 233271 219289 219885 207522 38 31
3 243501 228890 233821 219765 29 21
4 246943 231869 243729 229115 23 24
5 253087 236444 246882 231893 26 22
6 266749 249605 252798 236287 28 10
7 257024 241219 266449 249361 28 20
8 255372 239646 257095 241123 17 16
9 249457 235774 255611 239705 10 11
10 247620 232809 249630 235953 15 16
11 242135 229798 247783 232809 16 18
12 233461 220523 242339 230008 17 19
13 231464 219669 233904 220902 28 19
14 232804 217726 231947 220161 38 25
15 226061 214277 233347 218185 40 15
16 220946 206449 226750 214680 31 27
17 221219 208990 221809 206862 41 20
18 219381 208109 222657 210539 58 28
19 220363 207501 220876 209924 68 34
20 223703 211669 221752 209715 89 36
21 232432 221930 224974 213902 89 40
22 240293 231882 233585 224229 100 38
23 240732 232915 241490 234253 89 45
24 244382 239362 241826 234906 103 30
25 250457 246970 245216 241344 94 42
26 256407 254964 251173 248182 100 42
27 262191 261977 256605 255678 109 47
28 270481 272062 261647 262458 113 49
29 282350 282481 269709 272153 117 53
30 295461 295775 281418 282274 148 66
31 307664 306871 293962 295340 176 78
32 328386 325721 305987 306569 174 77
33 345897 340521 326321 325162 205 104
34 365396 358173 343717 339654 213 106
35 378174 369591 362773 357366 224 113
36 398797 385578 375790 368695 228 132
37 407261 389979 396370 384707 257 155
38 414144 398364 404752 389143 291 189
39 412922 394981 411731 397692 329 183
40 409282 393270 410469 393989 399 220
41 399761 383330 406698 392403 452 234
42 398044 382029 397445 382531 469 272
43 390403 376630 395592 381304 556 294
44 384964 371955 388396 375987 592 354
45 379744 369953 382823 371341 693 421
46 376303 367445 377751 369287 793 391
47 376773 370705 374224 366856 864 447
48 366615 361380 374737 370120 995 475
49 361895 360196 364981 360773 1122 531
50 365661 365070 360016 359672 1162 575
51 347712 347305 363714 364409 1273 603
52 334461 336927 345713 346599 1387 636
53 325236 329684 332481 336321 1413 690
54 325819 331123 323210 328927 1564 778
55 315877 322091 323855 330374 1755 802
56 307581 315236 313701 321353 1780 860
57 298333 307687 305386 314351 1803 859
58 277499 287526 296024 306839 1895 897
59 267843 278702 275165 286563 2058 916
60 253532 266824 265555 277880 2160 956
61 253431 266006 251306 266043 2339 1051
62 252105 264054 250938 265253 2422 1062
63 233456 248244 249649 263115 2504 1058
64 227096 243087 231142 247424 2635 1133
65 233191 254064 224717 242277 3046 1292
66 243265 265342 230482 252896 3312 1400
67 220707 242537 239908 263890 3080 1376
68 208067 232531 217330 241042 3480 1582
69 215397 242412 204603 230989 3559 1732
70 202922 230194 211324 240637 3898 1936
71 196903 225723 198731 228179 3833 1934
72 168051 194053 192717 223536 3510 1793
73 152368 178161 164052 192053 4159 2181
74 182266 218387 148460 176038 4314 2403
75 116964 146542 176963 215512 3910 2394
76 129822 164203 113157 144192 4635 2952
77 140998 182282 125015 161252 5830 3639
78 147436 198458 135223 178450 6084 4336
79 138425 187937 140600 193766 6598 4789
80 130830 182801 131526 182698 6961 5715
81 126499 182582 123492 176739 7371 6332
82 117618 174615 118453 175486 7605 6909
83 103998 158719 109157 166881 7724 7680
84 94373 153530 95882 150467 7671 8283
85 80821 136273 85791 144277 7711 8789
86 70903 126216 72751 126727 7400 8973
87 58546 108491 62947 115819 7056 9521
88 50441 98829 51144 98424 6673 9502
89 40717 84186 43275 88167 6017 9667
90 33190 72826 34303 73928 5595 9504
91 26669 60374 27342 62749 4928 9019
92 20509 50622 21605 50879 4262 7976
93 15033 38153 16180 41696 3295 6910
94 10274 29511 11598 30870 2447 5854
95 6733 20138 7842 23100 1684 4464
96 4717 15424 4997 15527 1282 3823
97 3272 11055 3458 11577 968 3002
98 2322 7848 2297 8093 726 2277
99 1540 5726 1635 5663 486 1773
100+ 3445 12034 1800 8935 839 3439
", header = FALSE)
  PxH <- (dat$V2 + dat$V4) / 2
  PxM <- (dat$V3 + dat$V5) / 2
  mxH <- DemBas_mx(PxH, dat$V6, N0 = 216496, D0 = dat$V6[1])
  mxM <- DemBas_mx(PxM, dat$V7, N0 = 203794, D0 = dat$V7[1])
  sob <- DemBas_sobremortalidad(mxH, mxM)
  expect_length(sob, 101L)
  expect_equal(sob[1], 1.167, tolerance = 1e-3)
  expect_equal(sob[10], 0.800, tolerance = 1e-3)
  expect_equal(sob[25], 3.231, tolerance = 1e-3)
  expect_equal(sob[101], 0.975, tolerance = 1e-3)
  expect_equal(max(sob), 3.231, tolerance = 1e-3)
  expect_equal(which.max(sob), 25L)
  expect_equal(sob[2:5], c(1.250, 1.133, 1.333, 0.900), tolerance = 1e-3)
  expect_equal(DemBas_sobremortalidad(0.00315, 0.00270, por_mil = TRUE),
               100 * 0.00315 / 0.00270)

  expect_error(DemBas_sobremortalidad(c(1, 2), c(1, 2, 3)))
  expect_error(DemBas_sobremortalidad(c(1, 2), c(1, 0)))
  expect_error(DemBas_sobremortalidad(c(1, NA), c(1, 2)))
})

test_that("DemBas_cruce_tasa localiza el primer cruce de E3.4 j)", {
  mx1000 <- c(
    9.12160, 0.84807, 0.49502, 0.33352, 0.27296,
    0.23258, 0.20229, 0.19221, 0.19225, 0.18219,
    0.18219, 0.18223, 0.19239, 0.21268, 0.25325,
    0.31411, 0.38518, 0.44618, 0.47682, 0.48721,
    0.48744, 0.48768, 0.48792, 0.48816, 0.48840,
    0.48864, 0.49907, 0.49932, 0.49957, 0.51002,
    0.52049, 0.55140, 0.58236, 0.62360, 0.67515,
    0.72681, 0.79907, 0.89203, 0.99549, 1.09927,
    1.22398, 1.35944, 1.50578, 1.68380, 1.87305,
    2.07374, 2.28609, 2.52075, 2.76762, 3.04801,
    3.34149, 3.64844, 3.99052, 4.35799, 4.76231,
    5.19386, 5.68611, 6.20842, 6.79514, 7.42672,
    8.12774, 8.89053, 9.74129, 10.68500, 11.73947,
    12.91226, 14.22468, 15.71228, 17.35403, 19.16595,
    21.20612, 23.43628, 25.96366, 28.83038, 32.10259,
    35.83456, 40.09691, 44.96477, 50.47392, 56.71130,
    63.73696, 71.61161, 80.38833, 90.15169, 100.87032,
    112.56462, 125.25733, 138.92967, 153.57492, 169.22923,
    185.87183, 203.41806, 222.05303, 241.69867, 262.24030,
    283.83279, 306.41026, 329.80973, 354.16667, 379.65616,
    406.15058, 434.57189, 462.12121, 491.86992, 832.50000
  )
  expect_equal(DemBas_cruce_tasa(0:104, mx1000, umbral = 9.12160, desde = 15),
               62)
  expect_equal(DemBas_cruce_tasa(0:104, mx1000, umbral = 9.12160), 62)
  expect_equal(DemBas_cruce_tasa(0:104, mx1000, umbral = 1000), NA_real_)
  mx_na <- mx1000; mx_na[63] <- NA  # edad 62 (indice 63, edades 0:104)
  expect_equal(DemBas_cruce_tasa(0:104, mx_na, umbral = 9.12160, desde = 15),
               63)
  expect_error(DemBas_cruce_tasa(0:10, mx1000))
})

test_that("DemBas_edad_mediana_grupos reproduce E7.6 (Censo 2001)", {
  lim <- seq(0, 100, by = 5)
  clm <- c(85911, 92513, 102256, 109534, 127413, 134465, 137048, 139654,
           128496, 99812, 90950, 82096, 77656, 95563, 93143, 73887,
           43371, 22984, 8610, 1768, 188)
  cue <- c(8576, 9328, 10496, 10900, 12793, 13653, 14365, 15242, 14162,
           10529, 9935, 9467, 10473, 13349, 13203, 10429, 6488, 3547,
           1424, 289, 31)
  expect_equal(DemBas_edad_mediana_grupos(lim, clm), 38.03, tolerance = 1e-2)
  expect_equal(DemBas_edad_mediana_grupos(lim, cue), 41.41, tolerance = 1e-2)
  # Primer grupo mediano (i == 1)
  expect_equal(DemBas_edad_mediana_grupos(c(0, 10), c(300, 100), amplitud = 10),
               20 / 3, tolerance = 1e-4)
  expect_equal(DemBas_edad_mediana_grupos(c(0, 10), c(100, 300), amplitud = 10),
               40 / 3, tolerance = 1e-4)
  expect_error(DemBas_edad_mediana_grupos(lim, clm[-1]))
  expect_error(DemBas_edad_mediana_grupos(lim, rep(0, length(lim))))
})

test_that("DemBas_cociente_localizacion reproduce E7.7 (ocupados universitarios)", {
  oc <- c(2500360, 495769, 382429, 371962, 690456, 207409, 921650,
          646825, 2815126, 1715025, 346697, 1035178, 2445701, 480767,
          242254, 870108, 117874)
  li <- c(204380, 48558, 37723, 26284, 50539, 18735, 90940, 44697,
          283453, 149143, 25135, 85985, 415451, 33902, 27186, 119233,
          10472)
  cl <- DemBas_cociente_localizacion(li, oc)
  expect_length(cl, 17L)
  expect_equal(cl[1], 0.796, tolerance = 1e-3)   # Andalucia
  expect_equal(cl[13], 1.655, tolerance = 1e-3)  # Madrid
  expect_equal(cl[16], 1.335, tolerance = 1e-3)  # Pais Vasco
  expect_equal(cl[15], 1.093, tolerance = 1e-3)  # Navarra
  expect_equal(which.max(cl), 13L)
  expect_equal(DemBas_cociente_localizacion(li, oc, sum(li), sum(oc)), cl)
  expect_equal(DemBas_cociente_localizacion(li, oc, 1675851, 16329713)[13],
               (415451 / 2445701) / (1675851 / 16329713), tolerance = 1e-6)
  expect_error(DemBas_cociente_localizacion(li, oc[-1]))
  expect_error(DemBas_cociente_localizacion(li, oc, total_regional = 0))
})

test_that("DemBas_tipologia_ramas reproduce E7.8 (cuatro ramas de actividad)", {
  tot <- c(2500360, 495769, 382429, 371962, 690456, 207409, 921650,
           646825, 2815126, 1715025, 346697, 1035178, 2445701, 480767,
           242254, 870108, 117874)
  ag <- c(312866, 35438, 22287, 8854, 34937, 12398, 85118, 62222,
          69287, 98072, 53874, 114500, 19599, 66203, 13146, 16595, 8923)
  ind <- c(289356, 113595, 68534, 33939, 49062, 39216, 160919, 131483,
           708921, 413876, 36100, 193581, 330361, 91918, 68088, 232592, 35753)
  con <- c(335948, 49259, 44355, 58289, 98458, 27999, 112887, 98559,
           291482, 204232, 49209, 127505, 235056, 60289, 24741, 82446, 11905)
  ser <- c(1562190, 297477, 247253, 270880, 507999, 127796, 562726, 354561,
           1745436, 998845, 207514, 599592, 1860685, 262357, 136279,
           538475, 61293)
  ramas <- c("Ag", "Ind", "Cons", "Serv")
  p <- cbind(Ag = 100 * ag / tot, Ind = 100 * ind / tot,
             Cons = 100 * con / tot, Serv = 100 * ser / tot)
  ccaa <- paste0("CCAA", seq_len(length(tot)))
  res <- DemBas_tipologia_ramas(p, nombres = ccaa)
  expect_s3_class(res, "data.frame")
  expect_equal(nrow(res), 17L * 4L)
  sub <- res[res$Rama == "Ag", ]
  expect_equal(sub$Media[1], 7.18, tolerance = 1e-2)
  expect_equal(sub$DE[1], 4.29, tolerance = 1e-2)
  expect_equal(sub$Umbral[1], 11.46, tolerance = 1e-2)
  s_ind <- res[res$Rama == "Ind", ]
  expect_equal(s_ind$Media[1], 18.91, tolerance = 1e-2)
  expect_equal(s_ind$DE[1], 6.87, tolerance = 1e-2)
  expect_equal(s_ind$Umbral[1], 25.78, tolerance = 1e-2)
  s_con <- res[res$Rama == "Cons", ]
  expect_equal(s_con$Umbral[1], 14.16, tolerance = 1e-2)
  s_ser <- res[res$Rama == "Serv", ]
  expect_equal(s_ser$Umbral[1], 68.54, tolerance = 1e-2)

  madrid <- res[res$Territorio == "CCAA13" & res$Rama == "Serv", ]
  expect_equal(madrid$rama_dominante, "Serv")
  expect_equal(madrid$clasificacion, "especializada")
  expect_true(madrid$Supera_umbral)
  rioja <- res[res$Territorio == "CCAA17" & res$Rama == "Ind", ]
  expect_equal(rioja$rama_dominante, "Serv")
  expect_equal(rioja$clasificacion, "especializada")
  expect_true(rioja$Supera_umbral)

  v <- DemBas_tipologia_ramas(c(12.5, 11.6, 13.4, 62.5), nombres = ramas)
  expect_equal(nrow(v), 4L)
  expect_true(all(is.na(v$DE)))
  expect_true(all(is.na(v$clasificacion)))
  expect_error(DemBas_tipologia_ramas(p, umbral = "otro"))
})

test_that("DemBas_completar_celda_tba resuelve las siete celdas de E3.3", {
  # Cuadro 2 (Espana 2003), con los guiones convertidos a NA
  tb <- data.frame(
    Edad = c("0", "1", "5", "10", "15", "20", "25", "30", "35", "40",
             "45", "50", "55", "60", "65", "70", "75", "80", "85", "90",
             "95", "100+"),
    n = c(1, 4, rep(5, 20)),
    nMx1000 = c(3.92, 0.27, 0.13, 0.16, 0.43, 0.57, 0.59, 0.81, 1.15,
                1.74, 2.58, 3.76, 5.69, 8.18, 13.46, 22.06, 38.44, 69.81,
                128.72, 216.74, 317.05, 482.58),
    nqx = c(0.00391, 0.00108, 0.00065, 0.00080, 0.00215, 0.00285, NA,
            0.00404, 0.00573, 0.00866, 0.01282, 0.01862, NA, 0.04008,
            0.06511, 0.10453, 0.17535, 0.29718, 0.48691, 0.70286,
            0.88432, 1.00000),
    npx = c(0.99609, NA, 0.99935, 0.99920, 0.99785, 0.99715, 0.99705,
            0.99596, 0.99427, 0.99134, 0.98718, 0.98138, 0.97195,
            0.95992, 0.93489, 0.89547, 0.82465, 0.70282, 0.51309,
            0.29714, NA, 0.00000),
    lx = c(100000, 99609, NA, 99437, 99357, 99144, 98862, 98570, 98172,
           97609, 96764, 95523, 93744, 91115, 87463, 81768, 73220,
           60381, NA, 21774, 6470, 748),
    ndx = c(391, 108, 65, 80, 213, 282, 291, 398, 563, 846, NA, 1779,
            2630, 3652, 5695, 8548, 12839, 17944, 20663, 15304, 5722, NA),
    nLx = c(99726, 398220, 497345, 496984, 496252, NA, 493580, 491856,
            489452, 485931, 480717, 473169, 462147, 446443, 423077,
            387471, NA, 257046, 160527, 70610, 18046, 1551),
    Tx = c(7959166, 7859439, 7461219, 6963875, 6466891, 5970639, NA,
           4982046, 4490190, 4000738, 3514807, 3034090, 2560921, NA,
           1652331, 1229255, 841784, 507779, 250734, 90207, 19597, 1551),
    ex = c(79.59, 78.90, 74.99, 70.03, 65.09, 60.22, 55.39, 50.54, NA,
           40.99, 36.32, 31.76, NA, 23.03, 18.89, 15.03, 11.50, 8.41,
           5.91, 4.14, 3.03, 2.07),
    stringsAsFactors = FALSE
  )

  expect_equal(DemBas_completar_celda_tba(tb, "5", "lx")$lx[3], 99501)
  expect_equal(DemBas_completar_celda_tba(tb, "100+", "ndx")$ndx[22], 748)
  expect_equal(DemBas_completar_celda_tba(tb, "25", "nqx")$nqx[7],
               0.00295, tolerance = 1e-5)
  expect_equal(DemBas_completar_celda_tba(tb, "95", "npx")$npx[21],
               0.11568, tolerance = 1e-5)
  expect_equal(DemBas_completar_celda_tba(tb, "20", "nLx")$nLx[6], 495015)
  expect_equal(DemBas_completar_celda_tba(tb, "60", "Tx")$Tx[14], 2098774)
  expect_equal(DemBas_completar_celda_tba(tb, "35", "ex")$ex[9],
               45.74, tolerance = 1e-2)

  # Otras vias de calculo con tablas minimas
  tb2 <- data.frame(Edad = c("0", "5"), n = c(1, 5),
                    lx = c(100000, NA), ndx = c(391, NA),
                    nLx = c(99726, 495000), Tx = c(600000, NA),
                    ex = c(6, 5), stringsAsFactors = FALSE)
  expect_equal(DemBas_completar_celda_tba(tb2, "5", "lx")$lx[2], 99609)
  expect_equal(DemBas_completar_celda_tba(tb2, "5", "Tx",
                                          amplitud = c(1, 5))$Tx[2],
               600000 - 99726)
  tb3 <- data.frame(Edad = c("0", "5"), n = c(1, 5),
                    lx = c(100000, NA), dx = c(391, NA),
                    nLx = c(99726, NA), Tx = c(NA, 1000),
                    ex = c(NA, 5), stringsAsFactors = FALSE)
  expect_equal(DemBas_completar_celda_tba(tb3, "5", "lx")$lx[2], 99609)
  expect_equal(DemBas_completar_celda_tba(tb3, "0", "Tx")$Tx[1], 1000 + 99726)

  expect_error(DemBas_completar_celda_tba(tb, "5", "nqx"), "NA")
  expect_error(DemBas_completar_celda_tba(tb, "XX", "lx"))
  expect_error(DemBas_completar_celda_tba(tb, "5", "inexistente"))
})

test_that("DemBas_tablavida_completa_tramo reproduce E3.2 sin cerrar la ultima edad", {
  PM <- c(117724, 121143, 125743, 129258, 137559)
  Def <- c(1769, 143, 101, 88, 69)
  Mx <- Def / PM
  tb <- DemBas_tablavida_completa_tramo(Mx, L_ult = 98209, T_ult = 6562207)
  expect_s3_class(tb, "tbl_df")
  expect_named(tb, c("Edad", "Mx1000", "qx", "px", "lx", "dx", "Lx", "Tx", "ex"))
  expect_equal(tb$Edad, c("0", "1", "2", "3", "4"))
  expect_equal(tb$Lx[5], 98209)
  expect_equal(tb$Tx[5], 6562207)
  expect_equal(tb$qx[5], 2 * Mx[5] / (2 + Mx[5]))
  expect_false(tb$qx[5] == 1)
  expect_equal(tb$ex, c(69.56, 69.61, 68.69, 67.75, 66.79), tolerance = 1e-2)
  expect_equal(tb$Lx[1], 0.3 * 100000 + 0.7 * tb$lx[2])
  expect_equal(tb$Lx[2], 0.4 * tb$lx[2] + 0.6 * tb$lx[3])
  expect_equal(tb$Tx[1], 6562207 + sum(tb$Lx[1:4]))

  expect_equal(DemBas_tablavida_completa_tramo(
    Mx, 98209, 6562207, f0 = 0.5, f1 = 0.5)$Lx[1],
    0.5 * 100000 + 0.5 * tb$lx[2])
  expect_error(DemBas_tablavida_completa_tramo(c(0.01, 0.001), 100, 1000))
  expect_error(DemBas_tablavida_completa_tramo(Mx, -1, 6562207))
  expect_error(DemBas_tablavida_completa_tramo(Mx, 98209, 6562207, f0 = 1.5))
  expect_error(DemBas_tablavida_completa_tramo(Mx, 98209, 6562207,
                                               edades = 1:3))
})
