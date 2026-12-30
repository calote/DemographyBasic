px_ccaa <- function() {
  data.frame(
    Periodo = "1 de enero de 2024",
    Sexo = "Total",
    Comunidades.y.ciudades.autónomas = c("01 Andalucía", "02 Aragón",
                                         "Total Nacional"),
    Edad.simple = "Todas las edades",
    value = c(100, 50, 500),
    stringsAsFactors = FALSE
  )
}

test_that("DemBas_ambitos_px lista CCAA, provincias y España", {
  px <- px_ccaa()
  a <- DemBas_ambitos_px(px, "ccaa")
  expect_equal(a$codigo, c("01", "02"))
  expect_equal(a$ambito, c("Andalucía", "Aragón"))
  expect_equal(a$etiqueta, c("01 Andalucía", "02 Aragón"))
  expect_equal(unique(a$columna), "Comunidades.y.ciudades.autónomas")

  e <- DemBas_ambitos_px(px, "espana")
  expect_equal(nrow(e), 1)
  expect_equal(e$codigo, "00")
  expect_equal(e$ambito, "España")
  expect_equal(e$etiqueta, "Total Nacional")

  px_prov <- data.frame(Provincias = c("41 Sevilla", "28 Madrid", "Total"),
                        value = c(1, 2, 3), stringsAsFactors = FALSE)
  p <- DemBas_ambitos_px(px_prov, "provincia")
  expect_equal(p$codigo, c("28", "41"))
  expect_equal(p$ambito, c("Madrid", "Sevilla"))
})

test_that("DemBas_resuelve_ambito_px acepta nombre, codigo y etiqueta", {
  px <- px_ccaa()
  r1 <- DemBas_resuelve_ambito_px(px, "Andalucia")
  expect_equal(r1$codigo, "01")
  expect_equal(r1$etiqueta, "01 Andalucía")
  expect_equal(r1$ambito_tipo, "ccaa")

  r2 <- DemBas_resuelve_ambito_px(px, "02")
  expect_equal(r2$ambito, "Aragón")

  r3 <- DemBas_resuelve_ambito_px(px, "01 Andalucía")
  expect_equal(r3$codigo, "01")

  r4 <- DemBas_resuelve_ambito_px(px, "España")
  expect_equal(r4$ambito_tipo, "espana")
  expect_equal(r4$etiqueta, "Total Nacional")

  px_prov <- data.frame(Provincias = c("41 Sevilla", "Total"), value = c(1, 2),
                        stringsAsFactors = FALSE)
  r5 <- DemBas_resuelve_ambito_px(px_prov, "sevilla")
  expect_equal(r5$ambito_tipo, "provincia")
  expect_equal(r5$codigo, "41")

  expect_error(DemBas_resuelve_ambito_px(px, "Narnia"), "no encontrado")
})

px_piramide <- function() {
  filas <- expand.grid(
    Periodo = c("1 de enero de 2024", "1 de enero de 2014"),
    Sexo = c("Hombres", "Mujeres", "Total"),
    Comunidades.y.ciudades.autónomas = c("01 Andalucía", "02 Aragón",
                                         "Total Nacional"),
    Edad.simple = c("Todas las edades", "0 años", "4 años", "5 años",
                    "85 y más años", "100 y más años"),
    stringsAsFactors = FALSE
  )
  filas$value <- 1
  # Valores distinguibles: Andalucía 2024 Hombres 0 y 4 años suman en 0-4
  sel <- filas$Periodo == "1 de enero de 2024" & filas$Sexo == "Hombres" &
    filas$Comunidades.y.ciudades.autónomas == "01 Andalucía" &
    filas$Edad.simple %in% c("0 años", "4 años")
  filas$value[sel] <- c(40, 60)
  filas
}

test_that("DemBas_datos_piramide_px agrupa por quinquenios y filtra", {
  d <- DemBas_datos_piramide_px(px_piramide(), "Andalucía", 2024)
  expect_equal(names(d), c("Edad", "Sexo", "Poblacion", "Caso"))
  expect_equal(levels(d$Edad), c("0-4", "5-9", "100+"))
  expect_setequal(unique(d$Caso), "2024")
  expect_equal(nrow(d), 6)
  expect_equal(d$Poblacion[d$Edad == "0-4" & d$Sexo == "Hombre"], 100)
  # El agregado "85 y más" no entra (solo queda el grupo abierto 100+)
  expect_false(any(d$Edad == "85-89"))
})

test_that("los ticks de porcentaje no se apelotonan (0.5 simple, 1 enfrentadas)", {
  f <- system.file("examples", "9663.px", package = "DemographyBasic")
  skip_if(!nzchar(f))
  px <- DemBas_read_px(f)
  d <- DemBas_datos_piramide_px(px, "España", c(2017, 2018))

  paso <- function(p) {
    b <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]$x$breaks
    diff(sort(unique(b[!is.na(b)])))[1]
  }
  p_enf <- DemBas_piramides_enfrentadas_ggplot2(d, porcentajes = TRUE,
                                                 UsaCaso = TRUE)
  expect_equal(paso(p_enf), 1)
  p1 <- DemBas_piramide_ggplot2(d[d$Caso == "2018", ], porcentajes = TRUE)
  expect_equal(paso(p1), 0.5)
})

test_that("DemBas_datos_piramide_px funciona con la ECP de ejemplo (9663)", {
  f <- system.file("examples", "9663.px", package = "DemographyBasic")
  skip_if(!nzchar(f))
  px <- DemBas_read_px(f)
  d <- DemBas_datos_piramide_px(px, "España", 2018)
  expect_equal(nrow(d), 42)
  expect_equal(length(levels(d$Edad)), 21)
  expect_equal(unique(d$Caso), "2018")
  expect_true(sum(d$Poblacion) > 0)
  expect_error(DemBas_datos_piramide_px(px, "España", 1990), "1 de enero")
})
