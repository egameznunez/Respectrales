tabla_prueba <- function(escena, mision, fecha, zona = "026047") {
  data.frame(escena = escena, mision = mision, fecha = as.Date(fecha), zona = zona)
}
callado <- function(x) suppressWarnings(suppressMessages(x))
ruta_esc <- function(...) testthat::test_path("fixtures", "esc", ...)

test_that("cada mision da su cita y su DOI, sin repetir", {
  doi <- c(L4 = "P9IAXOVV", L5 = "P9IAXOVV", L7 = "P9C7I13B", L8 = "P9OGBGM6", L9 = "P9OGBGM6")
  for (m in names(doi)) {
    x <- citar_datos(tabla_prueba("a", m, "2001-02-03"))
    expect_length(x$datos, 1L)
    expect_match(x$datos, paste0("https://doi.org/10.5066/", doi[[m]]), fixed = TRUE)
  }
  x <- citar_datos(tabla_prueba(letters[1:5], names(doi), "2001-02-03"))
  expect_length(x$datos, 3L)
  expect_length(x$atribucion, 5L)
  expect_identical(
    citar_datos(tabla_prueba("a", "L7", "2001-02-03"))$datos,
    paste0(
      "Earth Resources Observation and Science (EROS) Center. (2020). Landsat 7 Enhanced Thematic ",
      "Mapper Plus Level-2, Collection 2 [dataset]. U.S. Geological Survey. https://doi.org/10.5066/P9C7I13B"
    )
  )
})

test_that("Sentinel-2 lleva DOI solo desde la linea base 05.00", {
  nombre <- function(n) paste0("S2A_MSIL2A_20200315T171901_", n, "_R012_T14QMG_20200315T215412")
  nueva <- citar_datos(tabla_prueba(nombre("N0500"), "S2A", "2020-03-15"))
  expect_match(nueva$datos, "https://doi.org/10.5270/S2_-znk9xsj", fixed = TRUE)
  expect_identical(nueva$escenas$linea_base, "05.00")
  expect_false(any(grepl("Nota: el DOI", nueva$texto)))

  vieja <- citar_datos(tabla_prueba(nombre("N0214"), "S2A", "2020-03-15"))
  expect_identical(
    vieja$datos,
    paste0(
      "Copernicus Sentinel-2 (processed by ESA), 2020, MSI Level-2A BOA Reflectance Product, ",
      "processing baseline 02.14. European Space Agency."
    )
  )
  expect_true(any(grepl("Nota: el DOI", vieja$texto)))

  sin_base <- citar_datos(tabla_prueba("renombrada", "S2B", "2020-03-15"))
  expect_false(grepl("doi.org|baseline", sin_base$datos))

  ambas <- citar_datos(tabla_prueba(
    c(nombre("N0511"), nombre("N0214")), c("S2C", "S2A"), c("2025-01-01", "2020-03-15")
  ))
  expect_length(ambas$datos, 2L)
  expect_match(ambas$datos[2L], "ESA), 2020, MSI", fixed = TRUE)
  expect_identical(ambas$atribucion, "Contiene datos modificados de Copernicus Sentinel-2 (2020, 2025)")
})

test_that("atribucion y credito llevan anios y fechas correctos", {
  uno <- citar_datos(tabla_prueba("a", "L8", "2025-03-08"))
  expect_identical(
    uno$atribucion,
    "Datos Landsat 8 Collection 2 Level-2 cortes\u00eda del U.S. Geological Survey (USGS), 2025"
  )
  expect_match(uno$credito, "^Datos: Landsat 8 C2 L2 SR \\(USGS\\), 2025-03-08\\. Proceso: Respectrales ")

  # Cinco escenas en desorden, una repetida
  varias <- citar_datos(tabla_prueba(
    c("c", "a", "b", "d", "a"), "L5",
    c("1999-05-01", "1994-01-02", "1999-01-01", "2003-07-07", "1994-01-02")
  ))
  expect_identical(varias$escenas$escena, c("a", "b", "c", "d"))
  expect_match(varias$atribucion, "1994, 1999, 2003$")
  expect_match(varias$credito, "1994-01-02 a 2003-07-07 (4 im\u00e1genes)", fixed = TRUE)
})

test_that("la tabla, las escenas, los indices y las composiciones dan las mismas citas", {
  tabla <- callado(buscar_escenas(ruta_esc()))
  tabla <- tabla[tabla$mision %in% c("L8", "S2C"), ]
  esc <- callado(leer_escenas(tabla))
  de_tabla <- citar_datos(tabla)
  expect_identical(citar_datos(esc), de_tabla)
  expect_identical(citar_datos(esc[1L]), citar_datos(esc[[1L]]))

  comp <- callado(combinar_bandas(esc, "color_verdadero", guardar = FALSE))
  expect_identical(citar_datos(comp), de_tabla)

  ind <- callado(calcular_indices(esc, c("MVI", "NDVI")))
  con_indices <- citar_datos(ind)
  expect_identical(con_indices$datos, de_tabla$datos)
  expect_identical(names(con_indices$indices), c("NDVI", "MVI"))
  catalogo <- indices()
  expect_identical(
    unname(con_indices$indices),
    paste0(c("NDVI", "MVI"), ": ", catalogo$referencia[match(c("NDVI", "MVI"), catalogo$indice)])
  )
  expect_length(de_tabla$indices, 0L)

  # Un objeto de otra sesion conserva los metadatos
  f <- tempfile(fileext = ".rds")
  on.exit(unlink(f), add = TRUE)
  saveRDS(ind, f)
  expect_identical(citar_datos(readRDS(f)), con_indices)
})

test_that("sin escenas da todos los productos y la impresion es la misma que texto", {
  x <- citar_datos()
  expect_s3_class(x, "citas")
  expect_length(x$datos, 4L)
  expect_length(x$atribucion, 6L)
  expect_true(all(grepl("AAAA", x$atribucion)))
  expect_identical(nrow(x$escenas), 0L)
  expect_identical(capture.output(print(x)), x$texto)
  expect_match(x$paquete, as.character(utils::packageVersion("Respectrales")), fixed = TRUE)
  expect_match(x$programas[2L], as.character(utils::packageVersion("terra")), fixed = TRUE)
  expect_false(any(grepl("Universidad", x$texto, ignore.case = TRUE)))
})

test_that("errores claros", {
  expect_error(citar_datos("C:/imagenes"), "buscar_escenas")
  expect_error(citar_datos(5), "No entend\u00ed")
  expect_error(citar_datos(list()), "No entend\u00ed")
  expect_error(citar_datos(list(1, 2)), "No entend\u00ed")
  expect_error(citar_datos(data.frame(a = 1)), "les falta")
  expect_error(citar_datos(tabla_prueba("a", "L8", "2025-03-08")[0L, ]), "vac\u00eda")
  expect_error(citar_datos(tabla_prueba("a", "L6", "2025-03-08")), "les falta")
  expect_error(citar_datos(tabla_prueba("a", "L8", NA)), "les falta")
})
