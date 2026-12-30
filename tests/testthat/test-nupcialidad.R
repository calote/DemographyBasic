# Valores literales de los ejercicios E5.1 y E5.2 de los apuntes (Tema 5) ----

# E5.1: Espa\u00f1a, matrimonios y poblaciones proyectadas a 1.07.2004
edades_e51 <- c("<15", as.character(15:59), "60+")
pob_v_e51 <- c(3184986, 226799, 231912, 238463, 246594, 257363, 271309,
               287399, 304464, 322629, 340756, 356837, 369846, 379163, 383790,
               384454, 382387, 378096, 373262, 368922, 365320, 361978, 358636,
               356080, 353323, 348319, 341899, 335757, 328699, 321269, 315313,
               308466, 299301, 288663, 278438, 269692, 261858, 254647, 249781,
               248081, 245189, 240704, 238677, 236133, 229993, 221865, 4006307)
pob_m_e51 <- c(3014817, 214768, 219773, 225930, 234096, 245558, 259801,
               275497, 291833, 308903, 325365, 339785, 351297, 359225, 363109,
               363518, 361596, 358107, 354435, 351215, 349067, 347621, 346420,
               346096, 345179, 341655, 336927, 332224, 326201, 320027, 315236,
               309146, 300677, 291041, 281628, 273215, 265786, 259102, 254915,
               254154, 252435, 249337, 248781, 247529, 242232, 234720, 5196422)
mat_v_e51 <- c(2, 2, 15, 24, 186, 398, 765, 1352, 2228, 3757, 6067, 9858,
               13795, 17543, 20236, 20218, 18978, 16529, 13572, 11298, 9051,
               7177, 5896, 4890, 4034, 3415, 2885, 2426, 1959, 1700, 1627,
               1385, 1243, 1163, 1004, 890, 815, 751, 702, 612, 520, 527, 515,
               387, 394, 366, 2992)
mat_m_e51 <- c(13, 22, 108, 229, 868, 1514, 2194, 3403, 5430, 8309, 11703,
               15808, 19438, 21061, 20899, 19019, 15836, 12569, 10172, 7963,
               6292, 4934, 4107, 3287, 2858, 2374, 2132, 1668, 1414, 1313,
               1117, 1011, 928, 792, 724, 607, 568, 514, 368, 352, 291, 287,
               243, 236, 152, 163, 857)
solt_v_e51 <- c(2, 2, 15, 24, 186, 397, 764, 1348, 2219, 3749, 6053, 9829,
                13738, 17446, 20116, 20035, 18718, 16205, 13147, 10752, 8426,
                6508, 5217, 4159, 3279, 2644, 2136, 1656, 1282, 1032, 905, 711,
                596, 513, 379, 306, 267, 260, 236, 176, 141, 146, 132, 109, 98,
                80, 602)
solt_m_e51 <- c(13, 22, 108, 229, 868, 1512, 2188, 3395, 5400, 8261, 11618,
                15677, 19228, 20801, 20594, 18596, 15305, 11972, 9459, 7172,
                5515, 4107, 3243, 2478, 2080, 1646, 1347, 1047, 826, 751, 582,
                486, 417, 348, 315, 239, 223, 188, 136, 136, 120, 88, 98, 101,
                40, 63, 338)
P_e51 <- 42640220
P_men15_e51 <- 6199803
M_e51 <- 216149

# E5.2: Comunidad de Madrid, 1985 (matrimonios de mujeres)
etiquetas_e52 <- c("15-19", "20-24", "25-29", "30-34", "35-39",
                   "40-44", "45-49", "50-54", "55-59", ">=60")
marcas_e52 <- c(17.5, 22.5, 27.5, 32.5, 37.5, 42.5, 47.5, 52.5, 57.5, 70)
mat_muj_e52 <- c(2369, 11423, 7682, 1798, 682, 321, 190, 157, 153, 271)
pob_fem_e52 <- c(201592, 196245, 186698, 172411, 175364, 154612,
                 136748, 146017, 135763, 418245)
P_e52 <- 4776692
P15plus_e52 <- 3640609


test_that("DemBas_pob_media_t: media aritm\u00e9tica vectorial", {
  expect_equal(DemBas_pob_media_t(1000, 1200), 1100)
  expect_equal(DemBas_pob_media_t(c(1000, 2000), c(1100, 2200)), c(1050, 2100))
  expect_equal(DemBas_pob_media_t(c(1000, 2000), 1100), c(1050, 1550))
  expect_error(DemBas_pob_media_t(c(1, 2), c(1, 2, 3)))
  expect_error(DemBas_pob_media_t("1000", 1200))
})


test_that("DemBas_dem_TBNup_t: E5.1 = 5,07 y E5.2 = 5,24 por mil", {
  expect_equal(round(DemBas_dem_TBNup_t(M_e51, PobMedia_t = P_e51), 2), 5.07)
  expect_equal(round(DemBas_dem_TBNup_t(sum(mat_muj_e52),
                                         PobMedia_t = P_e52), 2), 5.24)
  expect_equal(DemBas_dem_TBNup_t(1000, pob_ini = 100000, pob_fin = 101000),
               1000 * 1000 / 100500)
  expect_equal(DemBas_dem_TBNup_t(c(100, 200), c(10000, 20000)), c(10, 10))
  expect_error(DemBas_dem_TBNup_t(M_e51))
  expect_error(DemBas_dem_TBNup_t(M_e51, pob_ini = P_e51))
  expect_error(DemBas_dem_TBNup_t(M_e51, PobMedia_t = 0))
  expect_error(DemBas_dem_TBNup_t(c(1, 2), c(1000, 2000, 3000)))
})


test_that("DemBas_dem_TGNup_t: E5.1 = 5,93 y E5.2 = 6,88 por mil", {
  expect_equal(round(DemBas_dem_TGNup_t(M_e51,
                                        Pob15plus_t = P_e51 - P_men15_e51), 2),
               5.93)
  expect_equal(round(DemBas_dem_TGNup_t(M_e51, PobMedia_t = P_e51,
                                        PobMen15_t = P_men15_e51), 2), 5.93)
  expect_equal(round(DemBas_dem_TGNup_t(M_e51, PobMen15_t = P_men15_e51,
                                        pob_ini = P_e51, pob_fin = P_e51), 2),
               5.93)
  expect_equal(round(DemBas_dem_TGNup_t(sum(mat_muj_e52),
                                        Pob15plus_t = P15plus_e52), 2), 6.88)
  # Pob15plus_t tiene prioridad sobre las dem\u00e1s v\u00edas
  expect_equal(DemBas_dem_TGNup_t(1000, PobMedia_t = 1e6,
                                  PobMen15_t = 1e5, Pob15plus_t = 50000), 20)
  expect_error(DemBas_dem_TGNup_t(M_e51))
  expect_error(DemBas_dem_TGNup_t(M_e51, PobMedia_t = P_e51))
  expect_error(DemBas_dem_TGNup_t(M_e51,
                                  Pob15plus_t = P_men15_e51 - P_e51))
  expect_error(DemBas_dem_TGNup_t(c(1, 2),
                                  Pob15plus_t = c(10000, 20000, 30000)))
})


test_that("DemBas_dem_TENup_t: E5.1 a los 26 a\u00f1os y serie vectorial", {
  expect_equal(round(DemBas_dem_TENup_t(mat_v_e51[13], pob_v_e51[13]), 2), 37.30)
  expect_equal(round(DemBas_dem_TENup_t(mat_m_e51[13], pob_m_e51[13]), 2), 55.33)
  expect_equal(round(max(DemBas_dem_TENup_t(mat_v_e51, pob_v_e51)), 2), 52.73)
  expect_equal(round(max(DemBas_dem_TENup_t(mat_m_e51, pob_m_e51)), 2), 58.63)
  expect_equal(DemBas_dem_TENup_t(c(13738, 19228), c(369846, 351297),
                                  solteros = TRUE),
               DemBas_dem_TENup_t(c(13738, 19228), c(369846, 351297),
                                  solteros = FALSE))
  expect_error(DemBas_dem_TENup_t(c(1, 2, 3), c(1000, 2000)))
  expect_error(DemBas_dem_TENup_t(1, 0))
  expect_error(DemBas_dem_TENup_t(1, 1000, solteros = "si"))
})


test_that("DemBas_dem_ISNup_t: E5.2 = 658,70 por mil", {
  expect_equal(round(DemBas_dem_ISNup_t(mat_muj_e52, pob_fem_e52,
                                        amplitud = 5), 2), 658.70)
  expect_equal(DemBas_dem_ISNup_t(c(10, 20), c(1000, 2000), amplitud = 1), 20)
  expect_equal(DemBas_dem_ISNup_t(c(10, NA), c(1000, 2000), amplitud = 2), 20)
  expect_error(DemBas_dem_ISNup_t(c(1, 2), c(1000, 2000, 3000)))
  expect_error(DemBas_dem_ISNup_t(c(1, 2), c(1000, 2000), amplitud = 0))
  expect_error(DemBas_dem_ISNup_t(1, 0))
})


test_that("DemBas_dem_EdadMedia_abiertos_t: marcas de grupo y exclusi\u00f3n de abiertos", {
  # E5.1: edades simples 15..59, excluyendo <15 y 60+
  expect_equal(round(DemBas_dem_EdadMedia_abiertos_t(solt_m_e51,
                                                     edades_e51), 2), 29.20)
  expect_equal(round(DemBas_dem_EdadMedia_abiertos_t(solt_v_e51,
                                                     edades_e51), 2), 30.95)
  # E5.2: grupos quinquenales cerrados, excluyendo >=60 (25,56801 a\u00f1os)
  expect_equal(round(DemBas_dem_EdadMedia_abiertos_t(mat_muj_e52,
                                                     etiquetas_e52), 4), 25.5680)
  # E5.2: la edad media oficial (26,05) s\u00ed incluye la marca 70 de >=60
  expect_equal(round(DemBas_dem_EdadMedia_t(mat_muj_e52, marcas_e52), 2), 26.05)
  # Comprobaci\u00f3n directa de las marcas construidas: "15-19" -> 17,5; "15" -> 15,5
  expect_equal(DemBas_dem_EdadMedia_abiertos_t(c(1, 1), c("15-19", "20-24")), 20)
  expect_equal(DemBas_dem_EdadMedia_abiertos_t(c(1, 1), c("15", "16")), 16)
  expect_equal(DemBas_dem_EdadMedia_abiertos_t(c(1, 1), c("15 a 19", "20 a 24")), 20)
  expect_equal(DemBas_dem_EdadMedia_abiertos_t(c(1, 1), c(15, 16)), 16)
  expect_error(DemBas_dem_EdadMedia_abiertos_t(c(1, 1), c("15", "60+"),
                                               excluir_abiertos = FALSE))
  expect_error(DemBas_dem_EdadMedia_abiertos_t(c(1, 2, 3), c("15-19", "20-24")))
  expect_error(DemBas_dem_EdadMedia_abiertos_t(c(1, 1), c("15", "desconocido")))
  expect_error(DemBas_dem_EdadMedia_abiertos_t(c(0, 0), c("15", "16")))
})


test_that("DemBas_dem_EMNup_solt_t: edad media al primer matrimonio (E5.1)", {
  sel_e51 <- 2:46  # edades 15..59, sin los extremos abiertos <15 y 60+
  expect_equal(round(DemBas_dem_EMNup_solt_t(solt_m_e51[sel_e51],
                                             edades_x = 15:59), 2), 29.20)
  expect_equal(round(DemBas_dem_EMNup_solt_t(solt_v_e51[sel_e51],
                                             edades_x = 15:59), 2), 30.95)
  expect_equal(round(DemBas_dem_EMNup_solt_t(solt_m_e51,
                                             etiquetas_x = edades_e51), 2), 29.20)
  expect_equal(round(DemBas_dem_EMNup_solt_t(solt_v_e51,
                                             etiquetas_x = edades_e51), 2), 30.95)
  # NA y no finitos se excluyen
  edades_na <- c(15, NA, 17, Inf)
  expect_equal(DemBas_dem_EMNup_solt_t(c(10, 500, 30, 700),
                                       edades_x = edades_na),
               DemBas_dem_EdadMedia_t(c(10, 30), c(15.5, 17.5)))
  expect_error(DemBas_dem_EMNup_solt_t(solt_m_e51))
  expect_equal(DemBas_dem_EMNup_solt_t(c(10, 20), edades_x = c(15, NA)), 15.5)
  expect_error(DemBas_dem_EMNup_solt_t(c(10, 20), edades_x = c(NA, Inf)))
  expect_error(DemBas_dem_EMNup_solt_t(solt_m_e51, etiquetas_x = edades_e51,
                                       excluir_abiertos = FALSE))
})
