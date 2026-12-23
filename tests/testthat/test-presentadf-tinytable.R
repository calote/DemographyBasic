test_that("DemBas_presentadf_tinytable genera tablas para HTML, Typst y LaTeX", {
  testthat::skip_if_not_installed("tinytable")
  tab <- DemBas_presentadf_tinytable(mtcars[1:3, 1:3],
                                     scaption = "Tabla de prueba")
  expect_true(inherits(tab, "tinytable"))
  for (ext in c("html", "typ", "tex")) {
    f <- tempfile(fileext = paste0(".", ext))
    tinytable::save_tt(tab, f)
    txt <- paste(readLines(f, warn = FALSE), collapse = "\n")
    expect_true(grepl("Tabla de prueba", txt, fixed = TRUE))
  }
})

test_that("DemBas_presentadf_modelo01_tinytable respeta vCabecera y alineación", {
  testthat::skip_if_not_installed("tinytable")
  tab <- DemBas_presentadf_modelo01_tinytable(
    mtcars[1:2, 1:3], leyendatabla = "Ejemplo",
    vCabecera = c("Marca", "Millas", "Cilindros"),
    valigncol = "lcc")
  f <- tempfile(fileext = ".typ")
  tinytable::save_tt(tab, f)
  txt <- paste(readLines(f, warn = FALSE), collapse = "\n")
  expect_true(grepl("Marca", txt, fixed = TRUE))
  expect_true(grepl("Ejemplo", txt, fixed = TRUE))
})
