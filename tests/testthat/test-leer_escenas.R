ruta_esc <- function(...) {
  testthat::test_path("fixtures", "esc", ...)
}

copiar_dir <- function(origen, destino_padre, nombre = basename(origen)) {
  dest <- file.path(destino_padre, nombre)
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  archivos <- list.files(origen, full.names = TRUE)
  file.copy(archivos, dest, recursive = TRUE)
  dest
}

crear_poligono_utm <- function(coords_mat, ids = "zona_total", crs = "EPSG:32614") {
  if (!is.list(coords_mat)) {
    coords_mat <- list(coords_mat)
  }
  filas <- list()
  for (i in seq_along(coords_mat)) {
    filas[[i]] <- cbind(i, 1L, coords_mat[[i]], 0L)
  }
  m <- do.call(rbind, filas)
  atrib <- data.frame(id_unidad = ids, stringsAsFactors = FALSE)
  terra::vect(m, type = "polygons", atts = atrib, crs = crs)
}

rect_coords <- function(xmin, xmax, ymin, ymax) {
  rbind(
    c(xmin, ymin),
    c(xmax, ymin),
    c(xmax, ymax),
    c(xmin, ymax),
    c(xmin, ymin)
  )
}

test_that("las seis cuentas hechas a mano y el uso exclusivo de Level-2 en MTL coinciden", {
  # Landsat 8 OLI (incluye claves repetidas en LEVEL1_RADIOMETRIC_RESCALING con otros valores)
  escs_oli <- suppressMessages(leer_escenas(ruta_esc("oli")))
  expect_s3_class(escs_oli, "escenas")
  expect_length(escs_oli, 1L)

  oli <- escs_oli[[1L]]
  expect_s3_class(oli, "escena")
  v_oli <- terra::values(oli$refl$r30, mat = TRUE)

  # Celda 1: DN = 0 -> sin dato (NA)
  expect_true(all(is.na(v_oli[1L, ])))
  # Celda 2: DN = 10000 -> 10000 * 0.0000275 - 0.2 = 0.075 (si usara Level-1 daria 0.10)
  expect_equal(unname(v_oli[2L, "azul"]), 0.075, tolerance = 1e-12)
  expect_equal(unname(v_oli[2L, "nir"]), 0.075, tolerance = 1e-12)
  # Celda 3: DN = 5000 -> 5000 * 0.0000275 - 0.2 = -0.0625 (negativo conservado)
  expect_equal(unname(v_oli[3L, "rojo"]), -0.0625, tolerance = 1e-12)

  # Sentinel-2 05.11 (archivos sin NoData en encabezado GDAL, como .jp2 reales)
  s2_511 <- suppressMessages(
    leer_escenas(ruta_esc("s2_511.SAFE"))
  )[[1L]]
  v_s2_10 <- terra::values(s2_511$refl$r10, mat = TRUE)
  v_s2_20 <- terra::values(s2_511$refl$r20, mat = TRUE)

  # Celda 1: DN = 0 -> NA
  expect_true(all(is.na(v_s2_10[1L, ])))
  expect_true(all(is.na(v_s2_20[1L, ])))
  # Celda 2: DN = 2000 -> (2000 - 1000) / 10000 = 0.1
  expect_equal(unname(v_s2_10[2L, "azul"]), 0.1, tolerance = 1e-12)
  expect_equal(unname(v_s2_20[2L, "swir1"]), 0.1, tolerance = 1e-12)
  # Celda 3: DN = 900 -> (900 - 1000) / 10000 = -0.01 (negativo conservado)
  expect_equal(unname(v_s2_10[3L, "verde"]), -0.01, tolerance = 1e-12)
  expect_equal(unname(v_s2_20[3L, "borde_rojo"]), -0.01, tolerance = 1e-12)
  # Celda 4: DN = 1000 -> (1000 - 1000) / 10000 = exactamente 0 (no NA)
  expect_false(anyNA(v_s2_10[4L, ]))
  expect_false(anyNA(v_s2_20[4L, ]))
  expect_identical(unname(v_s2_10[4L, ]), rep(0, 4L))
  expect_identical(unname(v_s2_20[4L, ]), rep(0, 7L))

  # Sentinel-2 02.14 (sin BOA_ADD_OFFSET: informa desplazamiento 0 y usa 665, 865, 1610)
  msgs_214 <- character(0)
  s2_214 <- withCallingHandlers(
    leer_escenas(ruta_esc("s2_214.SAFE")),
    message = function(m) {
      msgs_214 <<- c(msgs_214, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )[[1L]]
  expect_true(any(grepl("02\\.14.*desplazamiento 0", msgs_214)))
  v_214_10 <- terra::values(s2_214$refl$r10, mat = TRUE)
  expect_true(all(is.na(v_214_10[1L, ])))
  # Celda 4: DN = 1000 -> 1000 / 10000 = 0.1
  expect_equal(unname(v_214_10[4L, "nir"]), 0.1, tolerance = 1e-12)
  expect_identical(s2_214$meta$longitudes, c(rojo = 665, nir = 865, swir1 = 1610))
})

test_that("Sentinel-2 05.11 da NA en DN 0 y exactamente 0 en DN 1000 tambien cuando el archivo trae NoData=0 en encabezado", {
  tmp <- tempfile("s2_na0_")
  dir.create(tmp, recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)

  safe_copia <- copiar_dir(
    ruta_esc("s2_511.SAFE"),
    tmp
  )

  # Reescribir las bandas de reflectancia grabando NAflag = 0 en el encabezado GDAL
  tifs <- list.files(
    file.path(safe_copia, "GRANULE"),
    recursive  = TRUE,
    full.names = TRUE,
    pattern    = "_B[0-9A]{2}_(10|20)m\\.tif$"
  )
  expect_length(tifs, 11L)

  for (f in tifs) {
    r_mem <- terra::rast(f) * 1
    f_tmp <- paste0(f, ".tmp.tif")
    terra::writeRaster(
      r_mem,
      f_tmp,
      overwrite = TRUE,
      wopt = list(datatype = "INT2U", NAflag = 0, gdal = "COMPRESS=DEFLATE")
    )
    unlink(f)
    file.rename(f_tmp, f)
  }

  esc <- suppressMessages(leer_escenas(safe_copia))[[1L]]
  v10 <- terra::values(esc$refl$r10, mat = TRUE)
  v20 <- terra::values(esc$refl$r20, mat = TRUE)

  expect_true(all(is.na(v10[1L, ])))
  expect_true(all(is.na(v20[1L, ])))
  expect_false(anyNA(v10[4L, ]))
  expect_false(anyNA(v20[4L, ]))
  expect_identical(unname(v10[4L, ]), rep(0, 4L))
  expect_identical(unname(v20[4L, ]), rep(0, 7L))
})

test_that("un desplazamiento BOA_ADD_OFFSET distinto por band_id se aplica a la banda correcta", {
  tmp <- tempfile("s2_off_banda_")
  dir.create(tmp, recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)

  safe_dir <- copiar_dir(
    ruta_esc("s2_511.SAFE"),
    tmp
  )

  # Asignar offset = -100 * (band_id + 1) para cada band_id 0..12
  ruta_xml <- file.path(safe_dir, "MTD_MSIL2A.xml")
  xml_txt <- paste(readLines(ruta_xml, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  nuevos_off <- paste(
    vapply(
      0:12,
      function(id) sprintf('        <BOA_ADD_OFFSET band_id="%d">%d</BOA_ADD_OFFSET>', id, -100L * (id + 1L)),
      character(1)
    ),
    collapse = "\n"
  )
  xml_mod <- sub(
    "(?s)<BOA_ADD_OFFSET_VALUES_LIST>.*?</BOA_ADD_OFFSET_VALUES_LIST>",
    paste0("<BOA_ADD_OFFSET_VALUES_LIST>\n", nuevos_off, "\n      </BOA_ADD_OFFSET_VALUES_LIST>"),
    xml_txt,
    perl = TRUE
  )
  writeLines(xml_mod, ruta_xml, useBytes = TRUE)

  esc <- suppressMessages(leer_escenas(safe_dir))[[1L]]
  v10 <- terra::values(esc$refl$r10, mat = TRUE)
  v20 <- terra::values(esc$refl$r20, mat = TRUE)

  # Celda 1 (DN = 0) sigue siendo NA en todas las bandas pese a tener sumas distintas
  expect_true(all(is.na(v10[1L, ])))
  expect_true(all(is.na(v20[1L, ])))

  # Celda 2 tiene DN = 2000 en todas las bandas:
  # B02 (id=1 -> -200): (2000 - 200)/10000 = 0.18
  # B03 (id=2 -> -300): (2000 - 300)/10000 = 0.17
  # B04 (id=3 -> -400): (2000 - 400)/10000 = 0.16
  # B05 (id=4 -> -500): (2000 - 500)/10000 = 0.15
  # B08 (id=7 -> -800): (2000 - 800)/10000 = 0.12
  # B8A (id=8 -> -900): (2000 - 900)/10000 = 0.11
  # B11 (id=11 -> -1200): (2000 - 1200)/10000 = 0.08
  # B12 (id=12 -> -1300): (2000 - 1300)/10000 = 0.07
  expect_equal(
    unname(v10[2L, ]),
    c(0.18, 0.17, 0.16, 0.12),
    tolerance = 1e-12
  )
  expect_equal(
    unname(v20[2L, ]),
    c(0.18, 0.17, 0.16, 0.15, 0.11, 0.08, 0.07),
    tolerance = 1e-12
  )
})

test_that("OLI asigna B5 a nir, TM y ETM+ asignan B4 a nir, swir2 es B7, opacidad -9999 da NA y meta$bandas cumple formato", {
  oli <- suppressMessages(leer_escenas(ruta_esc("oli")))[[1L]]
  tm  <- suppressMessages(leer_escenas(ruta_esc("tm")))[[1L]]

  msgs_etm <- character(0)
  etm <- withCallingHandlers(
    leer_escenas(ruta_esc("etm")),
    message = function(m) {
      msgs_etm <<- c(msgs_etm, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )[[1L]]
  # Landsat 7 posterior al 31 de mayo de 2003 informa sobre franjas sin dato
  expect_true(any(grepl("Landsat 7.*franjas sin dato.*no se rellenan", msgs_etm)))

  # En celda 4 cada banda n tiene DN = 7000 + n * 1000
  # B4: 11000 * 0.0000275 - 0.2 = 0.1025
  # B5: 12000 * 0.0000275 - 0.2 = 0.1300
  # B7: 14000 * 0.0000275 - 0.2 = 0.1850
  v_oli <- terra::values(oli$refl$r30, mat = TRUE)
  v_tm  <- terra::values(tm$refl$r30, mat = TRUE)
  v_etm <- terra::values(etm$refl$r30, mat = TRUE)

  expect_equal(unname(v_oli[4L, "nir"]), 0.1300, tolerance = 1e-12)
  expect_equal(unname(v_tm[4L, "nir"]),  0.1025, tolerance = 1e-12)
  expect_equal(unname(v_etm[4L, "nir"]), 0.1025, tolerance = 1e-12)

  expect_equal(unname(v_oli[4L, "swir2"]), 0.1850, tolerance = 1e-12)
  expect_equal(unname(v_tm[4L, "swir2"]),  0.1850, tolerance = 1e-12)
  expect_equal(unname(v_etm[4L, "swir2"]), 0.1850, tolerance = 1e-12)

  # Opacidad en TM y ETM+: -9999 -> NA, 0 -> 0.0, 150 -> 0.15, 320 -> 0.32
  op_tm <- as.vector(terra::values(tm$aerosol))[1:4]
  expect_true(is.na(op_tm[1L]))
  expect_equal(op_tm[2:4], c(0, 0.15, 0.32), tolerance = 1e-12)

  # QA_PIXEL, QA_RADSAT y SR_QA_AEROSOL conservan 0 como valor real (no NA)
  expect_identical(as.numeric(terra::values(oli$calidad)[5L]), 0)
  expect_identical(as.numeric(terra::values(oli$saturacion)[1L]), 0)
  expect_identical(as.numeric(terra::values(oli$aerosol)[1L]), 0)

  # meta$bandas: solo reflectancia (6 en Landsat con SR_B*, 11 en S2 con B02..B12)
  expect_identical(nrow(oli$meta$bandas), 6L)
  expect_identical(oli$meta$bandas$codigo, c("SR_B2", "SR_B3", "SR_B4", "SR_B5", "SR_B6", "SR_B7"))
  expect_identical(tm$meta$bandas$codigo,  c("SR_B1", "SR_B2", "SR_B3", "SR_B4", "SR_B5", "SR_B7"))
  expect_identical(etm$meta$bandas$codigo, c("SR_B1", "SR_B2", "SR_B3", "SR_B4", "SR_B5", "SR_B7"))
  expect_true(is.na(oli$meta$linea_base))
  expect_identical(oli$meta$longitudes, c(rojo = 655, nir = 865, swir1 = 1609))
  expect_identical(tm$meta$longitudes,  c(rojo = 660, nir = 830, swir1 = 1650))
  expect_identical(etm$meta$longitudes, c(rojo = 660, nir = 835, swir1 = 1650))

  s2 <- suppressMessages(
    leer_escenas(ruta_esc("s2_511.SAFE"))
  )[[1L]]
  expect_identical(nrow(s2$meta$bandas), 11L)
  expect_identical(
    s2$meta$bandas$codigo,
    c("B02", "B03", "B04", "B08", "B02", "B03", "B04", "B05", "B8A", "B11", "B12")
  )
  expect_null(s2$saturacion)
  expect_equal(s2$meta$longitudes, c(rojo = 664.6, nir = 864.7, swir1 = 1613.7), tolerance = 1e-9)
  # SCL conserva 0 y AOT convierte 0 en NA y 150 -> 0.15
  expect_identical(as.numeric(terra::values(s2$calidad)[1L]), 0)
  aot_vals <- as.vector(terra::values(s2$aerosol))[1:3]
  expect_true(is.na(aot_vals[1L]))
  expect_equal(aot_vals[2:3], c(0.15, 0.32), tolerance = 1e-12)
})

test_that("la misma escena en carpeta, _MTL.txt, .tar y .tar.gz o en .SAFE y .zip da valores identicos y SpatRaster no esta en memoria", {
  tmp_tgz <- tempfile("tgz_clean_")
  dir.create(tmp_tgz)
  on.exit(unlink(tmp_tgz, recursive = TRUE, force = TRUE), add = TRUE)
  f_tgz_tmp <- file.path(tmp_tgz, "oli.tar.gz")
  file.copy(ruta_esc("oli.tar.gz"), f_tgz_tmp)
  archivos_tgz_antes <- list.files(tmp_tgz, all.files = TRUE, no.. = TRUE)

  # Reiniciar CPL_VSIL_GZIP_WRITE_PROPERTIES para comprobar que:
  # 1) sin .tar.gz se restaura al salir; 2) con .tar.gz queda en "NO" el resto de la sesion
  terra::setGDALconfig("CPL_VSIL_GZIP_WRITE_PROPERTIES", "")

  oli_dir <- suppressMessages(leer_escenas(ruta_esc("oli")))[[1L]]
  expect_identical(unname(terra::getGDALconfig("CPL_VSIL_GZIP_WRITE_PROPERTIES")), "")

  oli_mtl <- suppressMessages(
    leer_escenas(ruta_esc("oli", "LC08_026047_20230825_MTL.txt"))
  )[[1L]]
  oli_tar <- suppressMessages(leer_escenas(ruta_esc("oli.tar")))[[1L]]
  expect_warning(
    escs_tgz <- suppressMessages(leer_escenas(f_tgz_tmp)),
    regexp = "tar\\.gz.*lento"
  )
  expect_identical(unname(terra::getGDALconfig("CPL_VSIL_GZIP_WRITE_PROPERTIES")), "NO")
  oli_tgz <- escs_tgz[[1L]]

  # Ningun SpatRaster esta en memoria
  for (obj in list(oli_dir, oli_mtl, oli_tar, oli_tgz)) {
    expect_false(any(terra::inMemory(obj$refl$r30)))
    expect_false(any(terra::inMemory(obj$calidad)))
    expect_false(any(terra::inMemory(obj$saturacion)))
    expect_false(any(terra::inMemory(obj$aerosol)))
  }

  expect_equal(terra::values(oli_dir$refl$r30), terra::values(oli_mtl$refl$r30), tolerance = 1e-12)
  expect_equal(terra::values(oli_dir$refl$r30), terra::values(oli_tar$refl$r30), tolerance = 1e-12)
  expect_equal(terra::values(oli_dir$refl$r30), terra::values(oli_tgz$refl$r30), tolerance = 1e-12)
  expect_identical(terra::values(oli_dir$calidad), terra::values(oli_tgz$calidad))
  expect_identical(terra::values(oli_dir$saturacion), terra::values(oli_tgz$saturacion))
  expect_identical(terra::values(oli_dir$aerosol), terra::values(oli_tgz$aerosol))

  # Despues de leer los valores del .tar.gz, la carpeta conserva exactamente los mismos archivos
  expect_identical(list.files(tmp_tgz, all.files = TRUE, no.. = TRUE), archivos_tgz_antes)

  s2_safe <- suppressMessages(
    leer_escenas(ruta_esc("s2_511.SAFE"))
  )[[1L]]
  s2_zip <- suppressMessages(leer_escenas(ruta_esc("s2_0511.zip")))[[1L]]

  for (obj in list(s2_safe, s2_zip)) {
    expect_false(any(terra::inMemory(obj$refl$r10)))
    expect_false(any(terra::inMemory(obj$refl$r20)))
    expect_false(any(terra::inMemory(obj$calidad)))
    expect_false(any(terra::inMemory(obj$aerosol)))
  }

  expect_equal(terra::values(s2_safe$refl$r10), terra::values(s2_zip$refl$r10), tolerance = 1e-12)
  expect_equal(terra::values(s2_safe$refl$r20), terra::values(s2_zip$refl$r20), tolerance = 1e-12)
  expect_identical(terra::values(s2_safe$calidad), terra::values(s2_zip$calidad))
  expect_equal(terra::values(s2_safe$aerosol), terra::values(s2_zip$aerosol), tolerance = 1e-12)
})

test_that("con poligono reproyecta al CRS de la escena y recorta con la extension exacta en 10, 20 y 30 m", {
  # Poligono en UTM 500045..500235 x 2100055..2100265, convertido a EPSG:4326
  pol_utm <- crear_poligono_utm(rect_coords(500045, 500235, 2100055, 2100265))
  pol_wgs84 <- terra::project(pol_utm, "EPSG:4326")

  oli <- suppressMessages(leer_escenas(ruta_esc("oli"), poligono = pol_wgs84))[[1L]]
  s2  <- suppressMessages(leer_escenas(ruta_esc("s2_0511.zip"), poligono = pol_wgs84))[[1L]]

  # Siguen sin cargarse en memoria tras aplicar window()
  expect_false(any(terra::inMemory(oli$refl$r30)))
  expect_false(any(terra::inMemory(s2$refl$r10)))
  expect_false(any(terra::inMemory(s2$refl$r20)))

  # Poligono devuelto en el sistema de la escena (EPSG:32614) con id_unidad
  expect_true(terra::same.crs(oli$poligono, oli$refl$r30))
  expect_true(terra::same.crs(s2$poligono, s2$refl$r10))
  expect_identical(names(oli$poligono), "id_unidad")

  # Cuentas hechas a mano de snap = "out" sobre origen (500000, 2100000):
  # 10 m: [500040, 500240] x [2100050, 2100270]
  # 20 m: [500040, 500240] x [2100040, 2100280]
  # 30 m: [500030, 500240] x [2100030, 2100270]
  expect_equal(as.vector(terra::ext(s2$refl$r10)),  c(xmin = 500040, xmax = 500240, ymin = 2100050, ymax = 2100270), tolerance = 1e-6)
  expect_equal(as.vector(terra::ext(s2$refl$r20)),  c(xmin = 500040, xmax = 500240, ymin = 2100040, ymax = 2100280), tolerance = 1e-6)
  expect_equal(as.vector(terra::ext(s2$calidad)),   c(xmin = 500040, xmax = 500240, ymin = 2100040, ymax = 2100280), tolerance = 1e-6)
  expect_equal(as.vector(terra::ext(s2$aerosol)),   c(xmin = 500040, xmax = 500240, ymin = 2100040, ymax = 2100280), tolerance = 1e-6)
  expect_equal(as.vector(terra::ext(oli$refl$r30)), c(xmin = 500030, xmax = 500240, ymin = 2100030, ymax = 2100270), tolerance = 1e-6)
  expect_equal(as.vector(terra::ext(oli$calidad)),  c(xmin = 500030, xmax = 500240, ymin = 2100030, ymax = 2100270), tolerance = 1e-6)

  # print.escenas() muestra numero, fecha, mision, zona, resolucion y recorte
  salida_txt <- paste(utils::capture.output(print(suppressMessages(
    leer_escenas(c(ruta_esc("oli.tar"), ruta_esc("s2_0511.zip")), poligono = pol_utm)
  ))), collapse = "\n")
  expect_match(salida_txt, "2023-08-25.*L8.*026047.*30 m.*recortada")
  expect_match(salida_txt, "2025-04-24.*S2C.*T14QMG.*10 y 20 m.*recortada")

  # Rechaza SpatVector sin columna id_unidad
  pol_sin_id <- pol_utm
  names(pol_sin_id) <- "otra_col"
  expect_error(
    suppressMessages(leer_escenas(ruta_esc("oli"), poligono = pol_sin_id)),
    regexp = "id_unidad.*leer_poligono"
  )
})

test_that("maneja poligono fuera, parcialmente fuera, una zona fuera de tres y poligono menor que un pixel", {
  # 1. Totalmente fuera de la escena (500000..501200)
  pol_fuera <- crear_poligono_utm(rect_coords(600000, 600500, 2100000, 2100500))
  expect_error(
    suppressMessages(leer_escenas(ruta_esc("oli"), poligono = pol_fuera)),
    regexp = "no toca"
  )

  # 2. Parcialmente fuera: 400 x 200 m (8 ha), mitad fuera a la izquierda de 500000
  pol_parcial <- crear_poligono_utm(rect_coords(499800, 500200, 2100100, 2100300))
  expect_warning(
    oli_parc <- suppressMessages(leer_escenas(ruta_esc("oli"), poligono = pol_parcial))[[1L]],
    regexp = "parte cubierta"
  )
  # area_poligono_ha conserva la superficie completa (8 ha), poligono recortado queda en 4 ha
  expect_equal(oli_parc$meta$area_poligono_ha, 8, tolerance = 0.05)
  expect_equal(sum(terra::expanse(oli_parc$poligono, unit = "ha")), 4, tolerance = 0.05)

  # 3. Tres zonas: una fuera ("Zona_Fuera") y dos dentro ("Zona_A", "Zona_B")
  pol_3z <- crear_poligono_utm(
    list(
      rect_coords(500100, 500300, 2100100, 2100300),
      rect_coords(500400, 500600, 2100400, 2100600),
      rect_coords(505000, 505200, 2105000, 2105200)
    ),
    ids = c("Zona_A", "Zona_B", "Zona_Fuera")
  )
  avisos_3z <- character(0)
  oli_3z <- withCallingHandlers(
    suppressMessages(leer_escenas(ruta_esc("oli"), poligono = pol_3z))[[1L]],
    warning = function(w) {
      avisos_3z <<- c(avisos_3z, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_true(any(grepl("Zona_Fuera", avisos_3z)))
  expect_identical(as.data.frame(oli_3z$poligono)$id_unidad, c("Zona_A", "Zona_B"))

  # 4. Mas pequeno que un pixel sin contener ningun centro (centro 30 m en 500015, 2100015)
  pol_diminuto <- crear_poligono_utm(rect_coords(500001, 500004, 2100001, 2100004))
  expect_error(
    suppressMessages(leer_escenas(ruta_esc("oli"), poligono = pol_diminuto)),
    regexp = "centro de ning\u00fan p\u00edxel"
  )

  # Dos zonas dentro de la escena pero una sin centro de pixel: avisa cual y conserva la escena
  pol_una_dim <- crear_poligono_utm(
    list(
      rect_coords(500100, 500300, 2100100, 2100300),
      rect_coords(500001, 500004, 2100001, 2100004)
    ),
    ids = c("Grande", "Diminuta")
  )
  expect_warning(
    suppressMessages(leer_escenas(ruta_esc("oli"), poligono = pol_una_dim)),
    regexp = "Diminuta"
  )

  # 5. Zona en L cuyo centroide interior cae lejos de centros de pixel pero cuya punta
  # encierra el centro (500195, 2100015): pasa por el respaldo tempfile() + global("max")
  # sin avisos ni archivos temporales residuales
  coords_l <- rbind(
    c(500010, 2100028),
    c(500190, 2100028),
    c(500190, 2100012),
    c(500200, 2100012),
    c(500200, 2100032),
    c(500010, 2100032),
    c(500010, 2100028)
  )
  pol_l <- crear_poligono_utm(coords_l, ids = "Zona_L")
  temps_antes <- list.files(tempdir(), pattern = "^centros_pol_")
  expect_no_warning(
    esc_l <- suppressMessages(leer_escenas(ruta_esc("oli"), poligono = pol_l))[[1L]]
  )
  expect_identical(as.data.frame(esc_l$poligono)$id_unidad, "Zona_L")
  expect_identical(list.files(tempdir(), pattern = "^centros_pol_"), temps_antes)
})

test_that("errores claros: tabla vacia, sin cantidad, sin desplazamiento en 05.11, banda faltante y bandas desalineadas", {
  tmp <- tempfile("errores_esc_")
  dir.create(tmp, recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)

  # 1. Tabla vacia
  tb_vacia <- suppressMessages(
    buscar_escenas(ruta_esc("oli"), fecha_inicio = "2099-01-01")
  )
  expect_identical(nrow(tb_vacia), 0L)
  expect_error(
    leer_escenas(tb_vacia),
    regexp = "vac\u00eda"
  )

  # 2. Sentinel-2 sin BOA_QUANTIFICATION_VALUE
  s2_sin_q <- copiar_dir(
    ruta_esc("s2_511.SAFE"),
    tmp,
    "s2_sin_q.SAFE"
  )
  f_xml_q <- file.path(s2_sin_q, "MTD_MSIL2A.xml")
  txt_q <- paste(readLines(f_xml_q, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  writeLines(sub("<BOA_QUANTIFICATION_VALUE[^>]*>[^<]*</BOA_QUANTIFICATION_VALUE>", "", txt_q), f_xml_q)
  expect_error(
    suppressMessages(leer_escenas(s2_sin_q)),
    regexp = "BOA_QUANTIFICATION_VALUE"
  )

  # 3. Sentinel-2 05.11 sin BOA_ADD_OFFSET
  s2_sin_off <- copiar_dir(
    ruta_esc("s2_511.SAFE"),
    tmp,
    "s2_sin_off.SAFE"
  )
  f_xml_o <- file.path(s2_sin_off, "MTD_MSIL2A.xml")
  txt_o <- paste(readLines(f_xml_o, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  writeLines(
    sub("(?s)<BOA_ADD_OFFSET_VALUES_LIST>.*?</BOA_ADD_OFFSET_VALUES_LIST>", "", txt_o, perl = TRUE),
    f_xml_o
  )
  expect_error(
    suppressMessages(leer_escenas(s2_sin_off)),
    regexp = "BOA_ADD_OFFSET.*04\\.00"
  )

  # 4. Banda faltante en carpeta descomprimida: indica cual falta y sugiere usar .tar/.zip quitando carpeta incompleta
  oli_falta <- copiar_dir(ruta_esc("oli"), tmp, "oli_falta")
  unlink(file.path(oli_falta, "LC08_026047_20230825_SR_B5.TIF"))
  expect_error(
    suppressMessages(leer_escenas(oli_falta)),
    regexp = "SR_B5.*\\.tar.*carpeta"
  )

  # 5. Bandas desalineadas
  oli_des <- copiar_dir(ruta_esc("oli"), tmp, "oli_des")
  f_b6 <- file.path(oli_des, "LC08_026047_20230825_SR_B6.TIF")
  r_des <- terra::rast(
    nrows = 40L, ncols = 40L,
    xmin = 500015, xmax = 501215, ymin = 2100000, ymax = 2101200,
    crs = "EPSG:32614"
  )
  terra::values(r_des) <- 12000L
  terra::writeRaster(r_des, f_b6, overwrite = TRUE, wopt = list(datatype = "INT2U"))
  expect_error(
    suppressMessages(leer_escenas(oli_des)),
    regexp = "desalineada"
  )
})

test_that("sin AOT ni opacidad avisa y aerosol es NULL; con dos escenas y una danada avisa y devuelve la buena", {
  tmp <- tempfile("op_aot_lote_")
  dir.create(tmp, recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)

  # TM sin archivo SR_ATMOS_OPACITY
  tm_sin_op <- copiar_dir(ruta_esc("tm"), tmp, "tm_sin_op")
  unlink(list.files(tm_sin_op, pattern = "ATMOS_OPACITY", full.names = TRUE))
  expect_warning(
    esc_tm <- suppressMessages(leer_escenas(tm_sin_op))[[1L]],
    regexp = "opacidad.*NULL"
  )
  expect_null(esc_tm$aerosol)

  # Sentinel-2 sin archivo AOT_20m
  s2_sin_aot <- copiar_dir(
    ruta_esc("s2_511.SAFE"),
    tmp,
    "s2_sin_aot.SAFE"
  )
  unlink(list.files(s2_sin_aot, recursive = TRUE, pattern = "_AOT_20m", full.names = TRUE))
  expect_warning(
    esc_s2 <- suppressMessages(leer_escenas(s2_sin_aot))[[1L]],
    regexp = "AOT.*NULL"
  )
  expect_null(esc_s2$aerosol)

  # OLI sin SR_QA_AEROSOL es error de esa escena; en lote de 2 escenas avisa y devuelve la buena
  dir_lote <- file.path(tmp, "lote_dos")
  dir.create(dir_lote)
  oli_rota <- copiar_dir(ruta_esc("oli"), dir_lote, "oli_rota")
  unlink(list.files(oli_rota, pattern = "SR_QA_AEROSOL", full.names = TRUE))
  file.copy(ruta_esc("s2_0511.zip"), file.path(dir_lote, "s2_0511.zip"))

  tabla_dos <- suppressMessages(buscar_escenas(dir_lote))
  expect_identical(nrow(tabla_dos), 2L)

  expect_warning(
    res_lote <- suppressMessages(leer_escenas(tabla_dos)),
    regexp = "LC08_L2SP_026047_20230825_20230902_02_T1.*SR_QA_AEROSOL"
  )
  expect_s3_class(res_lote, "escenas")
  expect_length(res_lote, 1L)
  expect_identical(
    names(res_lote),
    "S2C_MSIL2A_20250424T171901_N0511_R012_T14QMG_20250424T215412"
  )
})

test_that("guardar = TRUE escribe GeoTIFF exactos, enmascara fuera del contorno, no sobrescribe y limpia provisionales", {
  tmp <- tempfile("guardar_esc_")
  dir.create(tmp, recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)

  # Triangulo cuyos vertices cubren [500000, 500360] x [2100000, 2100360],
  # dejando la esquina superior izquierda del rectangulo fuera del contorno
  triangulo <- rbind(
    c(500000, 2100000),
    c(500360, 2100000),
    c(500360, 2100360),
    c(500000, 2100000)
  )
  pol_tri <- crear_poligono_utm(triangulo)

  # 1. Landsat con carpeta_salida = NULL -> escribe en dirname(ruta)/RES_REFLECTANCIA/..._recorte
  dir_esc_padre <- file.path(tmp, "contenedor")
  dir.create(dir_esc_padre)
  oli_copia <- copiar_dir(ruta_esc("oli"), dir_esc_padre, "oli")

  escs_g <- suppressMessages(
    leer_escenas(oli_copia, poligono = pol_tri, guardar = TRUE, carpeta_salida = NULL)
  )
  oli_g <- escs_g[[1L]]

  # Nunca escribe dentro de la carpeta de la escena
  expect_false(dir.exists(file.path(oli_copia, "RES_REFLECTANCIA")))
  dir_res_l8 <- file.path(dir_esc_padre, "RES_REFLECTANCIA", "20230825_L8_026047_recorte")
  expect_true(dir.exists(dir_res_l8))

  f_refl_30 <- file.path(dir_res_l8, "20230825_L8_REFL_30m.tif")
  f_qa_30   <- file.path(dir_res_l8, "20230825_L8_QA_PIXEL_30m.tif")
  f_rad_30  <- file.path(dir_res_l8, "20230825_L8_QA_RADSAT_30m.tif")
  expect_true(all(file.exists(c(f_refl_30, f_qa_30, f_rad_30))))

  # Sin archivos provisionales .p_*
  expect_length(list.files(dir_res_l8, all.files = TRUE, pattern = "^\\.p_"), 0L)

  r_refl_disco <- terra::rast(f_refl_30)
  r_qa_disco   <- terra::rast(f_qa_30)
  r_rad_disco  <- terra::rast(f_rad_30)
  expect_identical(names(r_refl_disco), c("azul", "verde", "rojo", "nir", "swir1", "swir2"))
  expect_identical(terra::datatype(r_refl_disco), rep("FLT4S", 6L))
  expect_identical(sum(grepl("NoData Value=-9999", terra::describe(f_refl_30), fixed = TRUE)), 6L)

  # QA_PIXEL y QA_RADSAT quedan con NoData entero valido (65535), nunca "nan"
  desc_qa  <- terra::describe(f_qa_30)
  desc_rad <- terra::describe(f_rad_30)
  expect_false(any(grepl("NoData Value=nan", desc_qa, ignore.case = TRUE)))
  expect_false(any(grepl("NoData Value=nan", desc_rad, ignore.case = TRUE)))
  expect_true(any(grepl("NoData Value=65535", desc_qa, fixed = TRUE)))
  expect_true(any(grepl("NoData Value=65535", desc_rad, fixed = TRUE)))

  masc_30 <- terra::values(
    terra::rasterize(oli_g$poligono, terra::rast(oli_g$calidad), field = 1L, background = 0L, touches = FALSE),
    mat = FALSE
  ) == 1

  v_mem_30  <- terra::values(oli_g$refl$r30, mat = TRUE)
  v_dsk_30  <- terra::values(r_refl_disco, mat = TRUE)
  qa_mem_30 <- terra::values(oli_g$calidad, mat = FALSE)
  qa_dsk_30 <- terra::values(r_qa_disco, mat = FALSE)
  rd_mem_30 <- terra::values(oli_g$saturacion, mat = FALSE)
  rd_dsk_30 <- terra::values(r_rad_disco, mat = FALSE)

  expect_true(any(masc_30) && any(!masc_30))
  # Dentro del poligono coinciden con tolerancia 1e-6
  expect_equal(v_dsk_30[masc_30, ], v_mem_30[masc_30, ], tolerance = 1e-6)
  expect_identical(qa_dsk_30[masc_30], qa_mem_30[masc_30])
  expect_identical(rd_dsk_30[masc_30], rd_mem_30[masc_30])
  # Fuera del poligono: reflectancia NA, QA_PIXEL = 1, QA_RADSAT = 0
  expect_true(all(is.na(v_dsk_30[!masc_30, ])))
  expect_true(all(qa_dsk_30[!masc_30] == 1))
  expect_true(all(rd_dsk_30[!masc_30] == 0))

  # No sobrescribe si ya existen
  md5_antes <- tools::md5sum(c(f_refl_30, f_qa_30, f_rad_30))
  avisos_sob <- character(0)
  withCallingHandlers(
    suppressMessages(leer_escenas(oli_copia, poligono = pol_tri, guardar = TRUE, carpeta_salida = NULL)),
    warning = function(w) {
      avisos_sob <<- c(avisos_sob, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_length(avisos_sob, 3L)
  expect_true(all(grepl("no se sobrescribi\u00f3", avisos_sob)))
  expect_identical(tools::md5sum(c(f_refl_30, f_qa_30, f_rad_30)), md5_antes)

  # 2. Sentinel-2 con poligono pasado como ruta de archivo (.gpkg) -> sufijo con nombre de archivo y SCL = 0 fuera
  f_pol_gpkg <- file.path(tmp, "zona_estudio_muy_larga_extra.gpkg")
  terra::writeVector(pol_tri, f_pol_gpkg, overwrite = TRUE)
  dir_sal_s2 <- file.path(tmp, "sal_s2")

  s2_g <- suppressMessages(
    leer_escenas(ruta_esc("s2_0511.zip"), poligono = f_pol_gpkg, guardar = TRUE, carpeta_salida = dir_sal_s2)
  )[[1L]]

  # Sufijo truncado a 15 caracteres: "zona_estudio_mu"
  dir_res_s2 <- file.path(dir_sal_s2, "RES_REFLECTANCIA", "20250424_S2C_T14QMG_zona_estudio_mu")
  expect_true(dir.exists(dir_res_s2))

  f_r10 <- file.path(dir_res_s2, "20250424_S2C_REFL_10m.tif")
  f_r20 <- file.path(dir_res_s2, "20250424_S2C_REFL_20m.tif")
  f_scl <- file.path(dir_res_s2, "20250424_S2C_SCL_20m.tif")
  expect_true(all(file.exists(c(f_r10, f_r20, f_scl))))
  expect_length(list.files(dir_res_s2, all.files = TRUE, pattern = "^\\.p_"), 0L)

  # SCL queda con NoData entero valido (255), nunca "nan"
  desc_scl <- terra::describe(f_scl)
  expect_false(any(grepl("NoData Value=nan", desc_scl, ignore.case = TRUE)))
  expect_true(any(grepl("NoData Value=255", desc_scl, fixed = TRUE)))

  masc_20 <- terra::values(
    terra::rasterize(s2_g$poligono, terra::rast(s2_g$calidad), field = 1L, background = 0L, touches = FALSE),
    mat = FALSE
  ) == 1
  v20_mem <- terra::values(s2_g$refl$r20, mat = TRUE)
  v20_dsk <- terra::values(terra::rast(f_r20), mat = TRUE)
  scl_mem <- terra::values(s2_g$calidad, mat = FALSE)
  scl_dsk <- terra::values(terra::rast(f_scl), mat = FALSE)

  expect_equal(v20_dsk[masc_20, ], v20_mem[masc_20, ], tolerance = 1e-6)
  expect_true(all(is.na(v20_dsk[!masc_20, ])))
  expect_identical(scl_dsk[masc_20], scl_mem[masc_20])
  expect_true(all(scl_dsk[!masc_20] == 0))

  # Ruta de mas de 240 caracteres se rechaza antes de escribir
  ruta_larga <- file.path(tmp, paste(rep("carpeta_muy_larga_12345", 10L), collapse = "/"))
  expect_error(
    suppressMessages(leer_escenas(oli_copia, guardar = TRUE, carpeta_salida = ruta_larga)),
    regexp = "240 caracteres"
  )
})

test_that("guardar = TRUE procesa por bloques de 256 filas cuando una escena supera 256 filas", {
  tmp <- tempfile("bloques_600_")
  dir_esc600 <- file.path(tmp, "oli_600")
  dir_sal600 <- file.path(tmp, "salida")
  dir.create(dir_esc600, recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)

  pref600 <- "LC08_026047_20230825"
  file.copy(
    ruta_esc("oli", paste0(pref600, "_MTL.txt")),
    file.path(dir_esc600, paste0(pref600, "_MTL.txt"))
  )

  pl600 <- terra::rast(
    nrows = 600L, ncols = 4L,
    xmin = 500000, xmax = 500120, ymin = 2100000, ymax = 2118000,
    crs = "EPSG:32614"
  )
  for (n in 2:7) {
    r <- terra::rast(pl600)
    vals <- rep(10000L, 2400L)
    vals[2399L] <- 0L
    vals[2400L] <- 5000L
    terra::values(r) <- vals
    terra::writeRaster(
      r,
      file.path(dir_esc600, paste0(pref600, "_SR_B", n, ".TIF")),
      overwrite = TRUE,
      wopt = list(datatype = "INT2U", NAflag = 0, gdal = "COMPRESS=DEFLATE")
    )
  }
  for (suf in c("QA_PIXEL", "QA_RADSAT", "SR_QA_AEROSOL")) {
    r <- terra::rast(pl600)
    terra::values(r) <- if (suf == "QA_PIXEL") 21824L else 0L
    dt <- if (suf == "SR_QA_AEROSOL") "INT1U" else "INT2U"
    terra::writeRaster(
      r,
      file.path(dir_esc600, paste0(pref600, "_", suf, ".TIF")),
      overwrite = TRUE,
      wopt = list(datatype = dt, NAflag = NA, gdal = "COMPRESS=DEFLATE")
    )
  }

  msgs <- character(0)
  withCallingHandlers(
    leer_escenas(dir_esc600, guardar = TRUE, carpeta_salida = dir_sal600),
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )

  # 600 filas en bloques de 256: filas 1..256 (42 % -> 40 %), 257..512 (85 % -> 80 %), 513..600 (100 %)
  expect_true(any(grepl("Guardando 20230825_L8_REFL_30m\\.tif: 40 %", msgs)))
  expect_true(any(grepl("Guardando 20230825_L8_REFL_30m\\.tif: 80 %", msgs)))
  expect_true(any(grepl("Guardando 20230825_L8_REFL_30m\\.tif: 100 %", msgs)))

  f_out <- file.path(dir_sal600, "RES_REFLECTANCIA", "20230825_L8_026047", "20230825_L8_REFL_30m.tif")
  v_out <- terra::values(terra::rast(f_out), mat = TRUE)
  expect_identical(nrow(v_out), 2400L)
  expect_equal(unname(v_out[1L, "azul"]), 0.075, tolerance = 1e-6)
  expect_true(all(is.na(v_out[2399L, ])))
  expect_equal(unname(v_out[2400L, "swir2"]), -0.0625, tolerance = 1e-6)
})

test_that("funciona con espacios y acentos en rutas externas e internas de .tar y .zip, y no altera md5sum de entrada", {
  archivos_fx <- sort(list.files(ruta_esc(), recursive = TRUE, full.names = TRUE))
  md5_inicial <- tools::md5sum(archivos_fx)

  tmp <- tempfile("esp_acento_")
  dir_acento <- file.path(tmp, "Proyecto Vegetaci\u00f3n Urbana \u00e1\u00e9\u00ed\u00f3\u00fa")
  dir.create(dir_acento, recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)

  sub_oli <- copiar_dir(ruta_esc("oli"), dir_acento, "Escena L8 Coyoac\u00e1n")
  tar_acento <- file.path(dir_acento, "escena coyoac\u00e1n.tar")
  zip_acento <- file.path(dir_acento, "escena xochimilco \u00f3.zip")
  file.copy(ruta_esc("oli_acento.tar"), tar_acento)
  file.copy(ruta_esc("s2_acento.zip"), zip_acento)

  md5_comp_antes <- tools::md5sum(c(tar_acento, zip_acento))

  ref_oli <- suppressMessages(leer_escenas(ruta_esc("oli")))[[1L]]
  ref_s2  <- suppressMessages(leer_escenas(ruta_esc("s2_0511.zip")))[[1L]]

  res_tar <- suppressMessages(leer_escenas(tar_acento))[[1L]]
  res_zip <- suppressMessages(leer_escenas(zip_acento))[[1L]]
  res_dir <- suppressMessages(leer_escenas(sub_oli))[[1L]]

  expect_equal(terra::values(res_tar$refl$r30), terra::values(ref_oli$refl$r30), tolerance = 1e-12)
  expect_equal(terra::values(res_dir$refl$r30), terra::values(ref_oli$refl$r30), tolerance = 1e-12)
  expect_equal(terra::values(res_zip$refl$r10), terra::values(ref_s2$refl$r10), tolerance = 1e-12)
  expect_equal(terra::values(res_zip$refl$r20), terra::values(ref_s2$refl$r20), tolerance = 1e-12)

  # Las imagenes de entrada no cambian ni un byte
  expect_identical(tools::md5sum(c(tar_acento, zip_acento)), md5_comp_antes)
  expect_identical(tools::md5sum(archivos_fx), md5_inicial)
})

test_that("leer_escenas() sin argumento obligatorio muestra las 4 lineas de ayuda en espanol", {
  cond <- tryCatch(
    leer_escenas(),
    error = function(e) e
  )

  expect_s3_class(cond, "error")
  expect_null(conditionCall(cond))

  lineas <- strsplit(conditionMessage(cond), "\n", fixed = TRUE)[[1L]]
  expect_length(lineas, 4L)
  expect_match(lineas[1L], "escenas")
  expect_identical(
    lineas[2L],
    "Estructura: leer_escenas(escenas, poligono = NULL, guardar = FALSE, carpeta_salida = NULL)"
  )
  expect_match(lineas[3L], "^Ejemplo: leer_escenas\\(")
  expect_identical(lineas[4L], "Para ver la ayuda completa: ?leer_escenas")

  # Tambien cuando se pasan solo argumentos opcionales
  cond2 <- tryCatch(
    leer_escenas(guardar = FALSE),
    error = function(e) e
  )
  expect_identical(conditionMessage(cond2), conditionMessage(cond))

  # Los demas errores (por ejemplo escenas = NULL) no cambian
  expect_error(
    leer_escenas(NULL),
    regexp = "Debes indicar qu\u00e9 escenas deseas abrir"
  )
})
