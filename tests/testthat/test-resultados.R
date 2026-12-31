calculado <- function(carpeta, indices = c("NDVI", "NDWI"), poligono = NULL, ...) {
  suppressWarnings(suppressMessages(
    calcular_indices(leer_escenas(testthat::test_path("fixtures", "esc", carpeta), poligono), indices, ...)
  ))
}

guardar <- function(...) suppressMessages(resultados(...))

carpeta_nueva <- function(entorno = parent.frame()) {
  ruta <- tempfile("res \u00e1 ")
  do.call(on.exit, list(bquote(unlink(.(ruta), recursive = TRUE, force = TRUE)), add = TRUE), envir = entorno)
  ruta
}

leer_utf8 <- function(ruta) readLines(ruta, encoding = "UTF-8", warn = FALSE)

test_that("Landsat 8: archivos, valores iguales y tabla", {
  salida <- carpeta_nueva()
  r <- calculado("oli")
  d <- guardar(r, salida, min_pixeles_validos = 5)
  destino <- file.path(salida, "RES_INDICES", "20230825_L8_026047")
  mapas <- paste0("20230825_L8_", c("NDVI", "NDWI", "REFL_NEGATIVA", "AEROSOL_ALTO"), "_30m.tif")
  expect_setequal(
    list.files(destino, all.files = TRUE, no.. = TRUE),
    c(mapas, paste0(mapas, ".aux.xml"), sub("tif$", "qml", mapas), "20230825_L8_resumen.csv", "20230825_L8_CITA.txt")
  )
  for (nm in c("NDVI", "NDWI")) {
    guardado <- terra::rast(file.path(destino, paste0("20230825_L8_", nm, "_30m.tif")))
    expect_identical(names(guardado), nm)
    expect_equal(terra::values(guardado), terra::values(r[[1]]$indices$r30[[nm]]), tolerance = 1e-7)
    expect_true(terra::compareGeom(guardado, r[[1]]$indices$r30))
  }
  neg <- terra::values(terra::rast(file.path(destino, mapas[3])))
  expect_equal(neg, terra::values(r[[1]]$negativa$r30))

  # Aerosol alto: bits 6 y 7, solo donde QA_PIXEL esta limpio
  ae <- as.integer(terra::values(r[[1]]$aerosol))
  qa <- as.integer(terra::values(r[[1]]$calidad))
  esperado <- ifelse(is.na(ae) | is.na(qa) | bitwAnd(qa, 63L) != 0L, NA, as.integer(ae %/% 64 == 3))
  expect_equal(as.vector(terra::values(terra::rast(file.path(destino, mapas[4])))), esperado)

  csv <- utils::read.csv(file.path(destino, "20230825_L8_resumen.csv"), fileEncoding = "UTF-8-BOM")
  propio <- suppressMessages(diagnostico(r, min_pixeles_validos = 5))
  expect_equal(csv$media, propio$media)
  expect_equal(csv$archivo, mapas[1:2])
  expect_equal(csv$bandas, c("nir=SR_B5; rojo=SR_B4", "verde=SR_B3; nir=SR_B5"))
  expect_equal(csv$conversion_reflectancia[1], "SR_B5: 0.0000275/-0.2; SR_B4: 0.0000275/-0.2")
  expect_s3_class(d, "diagnostico")
  expect_true(all(file.exists(d$archivo)))
  expect_identical(
    leer_utf8(file.path(destino, "20230825_L8_CITA.txt")), enc2utf8(citar_datos(r)$texto)
  )
})

test_that("el .aux.xml describe el mapa y terra lo lee", {
  salida <- carpeta_nueva()
  r <- calculado("oli", "NDVI")
  d <- guardar(r, salida)
  v <- terra::values(r[[1]]$indices$r30)[, 1]
  v <- v[!is.na(v)]
  xml <- leer_utf8(paste0(d$archivo, ".aux.xml"))
  valor <- function(clave) as.numeric(sub(".*>(.*)</MDI>", "\\1", grep(paste0("STATISTICS_", clave, "\""), xml, value = TRUE)))
  expect_equal(valor("MINIMUM"), min(v))
  expect_equal(valor("MAXIMUM"), max(v))
  expect_equal(valor("MEAN"), mean(v))
  expect_equal(valor("STDDEV"), sqrt(mean((v - mean(v))^2)))
  expect_equal(valor("VALID_PERCENT"), 100 * length(v) / 1600)
  expect_true(any(grepl("LC08_L2SP_026047", xml)))
  expect_false(any(grepl("nversidad", xml)))
})

test_that("Sentinel-2 separa resoluciones y Landsat 5 y 7 guardan la opacidad", {
  salida <- carpeta_nueva()
  r <- calculado("s2_511.SAFE", c("NDVI", "NDMI"))
  d <- guardar(r, salida)
  expect_match(d$archivo[1], "NDVI_10m[.]tif$")
  expect_match(d$archivo[2], "NDMI_20m[.]tif$")
  nombres <- list.files(dirname(d$archivo[1]))
  expect_true(any(grepl("REFL_NEGATIVA_10m.tif$", nombres)))
  expect_true(any(grepl("REFL_NEGATIVA_20m.tif$", nombres)))
  expect_true(any(grepl("AEROSOL_20m.tif$", nombres)))

  r7 <- calculado("etm", "NDVI")
  d7 <- guardar(r7, salida)
  op <- terra::rast(sub("NDVI", "AEROSOL", d7$archivo))
  qa <- as.integer(terra::values(r7[[1]]$calidad))
  esperado <- as.vector(terra::values(r7[[1]]$aerosol))
  esperado[is.na(qa) | bitwAnd(qa, 59L) != 0L] <- NA
  expect_equal(as.vector(terra::values(op)), esperado, tolerance = 1e-6)
})

test_that("con poligono, el aerosol queda sin dato fuera", {
  salida <- carpeta_nueva()
  z <- terra::as.polygons(terra::ext(500000, 500300, 2100900, 2101200), crs = "EPSG:32614")
  z$id_unidad <- "a"
  # El poligono se pone a mano para tener pixeles fuera de la zona
  e <- calculado("oli", "NDVI")
  e[[1]]$poligono <- z
  d <- guardar(e, salida)
  a <- as.vector(terra::values(terra::rast(sub("NDVI", "AEROSOL_ALTO", d$archivo))))
  dentro <- rep(FALSE, 1600)
  dentro[as.vector(outer(1:10, 40 * (0:9), `+`))] <- TRUE
  expect_true(all(is.na(a[!dentro])))
  expect_true(any(!is.na(a[dentro])))
})

test_that("no mezcla ni sobrescribe sin permiso", {
  salida <- carpeta_nueva()
  r <- calculado("oli")
  d <- guardar(r, salida)
  destino <- dirname(d$archivo[1])
  antes <- tools::md5sum(list.files(destino, full.names = TRUE))
  expect_error(guardar(r, salida), "no se cambi\u00f3 nada")
  expect_error(guardar(calculado("oli", "SAVI"), salida), "sobrescribir = TRUE")
  expect_identical(tools::md5sum(list.files(destino, full.names = TRUE)), antes)

  expect_warning(guardar(calculado("oli", "NDVI"), salida, sobrescribir = TRUE), "20230825_L8_NDWI_30m.tif")
  csv <- utils::read.csv(file.path(destino, "20230825_L8_resumen.csv"), fileEncoding = "UTF-8-BOM")
  expect_equal(csv$indice, "NDVI")
})

test_that("si falla a la mitad no queda nada", {
  salida <- carpeta_nueva()
  r <- calculado("oli")
  testthat::local_mocked_bindings(escribir_csv_excel = function(...) detener("Disco lleno."))
  expect_error(guardar(r, salida), "Disco lleno")
  expect_length(list.files(file.path(salida, "RES_INDICES"), all.files = TRUE, no.. = TRUE), 0)
})

test_that("en lote sigue si una escena falla y detecta gemelas", {
  salida <- carpeta_nueva()
  a <- calculado("oli", "NDVI")
  b <- calculado("tm", "NDVI")
  lote <- structure(c(unclass(a), unclass(a), unclass(b)), class = "indices_calculados")
  expect_warning(d <- guardar(lote, salida), "misma fecha, misi\u00f3n y zona")
  expect_equal(nrow(d), 2)
  expect_length(list.files(file.path(salida, "RES_INDICES")), 2)
})

test_that("las paletas siguen a los scripts", {
  expect_equal(paletas_de_escena(c("NDVI", "NDWI", "FAI"))$NDVI[[1]], c(-1, -0.2, 0, 0.3, 0.8))
  expect_equal(paletas_de_escena(c("NDVI", "SAVI", "NDWI"))$NDVI[[1]], c(-0.2, 0, 0.2, 0.4, 0.6, 0.85))
  expect_equal(paletas_de_escena("NDVI")$NDVI[[1]], c(-0.2, 0, 0.2, 0.4, 0.6, 0.85))
  expect_setequal(names(paletas_de_escena("NDVI")), names(catalogo_indices()))
  expect_equal(range(paletas_de_escena("MVI")$MVI[[1]]), c(0, 16.5))
  for (p in paletas_de_escena("NDVI")) {
    expect_length(p[[2]], length(p[[1]]))
    expect_false(is.unsorted(p[[1]], strictly = TRUE))
  }
  conteo <- numeric(64)
  conteo[c(1, 2 + 8 + 1)] <- c(9999, 1)
  q <- lineas_qml_negativa(conteo)
  expect_true(any(grepl("value=\"10\".*verde \\+ NIR \\(menos de 0.1 %\\)", q)))
  expect_true(any(grepl("Sin p\u00edxeles", lineas_qml_negativa(numeric(64)))))
  expect_true(any(grepl("value=\"-0.02\"", lineas_qml_continuo(paletas_de_escena("FAI")$FAI))))
})

test_that("el CSV aguanta comillas, comas y coma decimal", {
  ruta <- tempfile(fileext = ".csv")
  viejo <- options(OutDec = ",")
  on.exit({
    options(viejo)
    unlink(ruta)
  }, add = TRUE)
  t <- data.frame(zona = c("Le\u00f3n, \"norte\"", NA), media = c(0.123456789012, NA), n = c(1e6, 2))
  escribir_csv_excel(t, ruta)
  expect_equal(readBin(ruta, "raw", 3), as.raw(c(0xEF, 0xBB, 0xBF)))
  expect_equal(leer_utf8(ruta)[2:3], c("\"Le\u00f3n, \"\"norte\"\"\",0.123456789012,1000000", ",,2"))
})

test_that("los errores dicen que hacer", {
  expect_error(resultados(), "Falta indicar 'indices'")
  expect_error(resultados(5), "calcular_indices")
  r <- calculado("oli", "NDVI")
  expect_error(guardar(r, tempfile(), sobrescribir = NA), "TRUE o FALSE")
  expect_error(guardar(r, tempfile(), FALSE, 1), "argumento que no conoce")
  expect_error(guardar(r, tempfile(), bufer = 1), "argumento que no conoce")
  expect_error(guardar(r, tempfile(), buffer_interno = -1), "buffer_interno")
  expect_error(guardar(r, file.path(tempdir(), strrep("a", 200))), "240 caracteres")
})

test_that("si un mapa est\u00e1 abierto en otro programa no cambian sus colores ni sus metadatos", {
  salida <- carpeta_nueva()
  r <- calculado("oli", "NDVI")
  guardar(r, salida)
  tif <- list.files(salida, "_NDVI_30m[.]tif$", recursive = TRUE, full.names = TRUE)
  otros <- c(paste0(tif, ".aux.xml"), sub("tif$", "qml", tif))
  for (f in otros) writeLines("anterior", f)
  # Una carpeta con ese nombre no se puede reemplazar, igual que un archivo abierto en Windows
  unlink(tif)
  dir.create(tif)
  writeLines("x", file.path(tif, "x"))
  expect_error(guardar(r, salida, sobrescribir = TRUE), "abierto o protegido")
  for (f in otros) expect_identical(readLines(f), "anterior")
})
