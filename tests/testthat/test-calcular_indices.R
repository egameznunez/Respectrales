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

# Reescribe un raster de prueba conservando su geometria exacta
reescribir_tif <- function(ruta, valores, datatype = "INT2U") {
  r <- terra::rast(ruta) * 1
  if (length(valores) == 1L) {
    terra::values(r) <- rep(valores, terra::ncell(r))
  } else {
    vals_actuales <- as.vector(terra::values(r))
    vals_actuales[seq_along(valores)] <- valores
    terra::values(r) <- vals_actuales
  }
  f_tmp <- paste0(ruta, ".tmp.tif")
  terra::writeRaster(
    r,
    f_tmp,
    overwrite = TRUE,
    wopt = list(datatype = datatype, gdal = "COMPRESS=DEFLATE", progress = 0)
  )
  unlink(ruta)
  file.rename(f_tmp, ruta)
  invisible(ruta)
}

# Ajusta una escena Landsat copiada para usar MULT = 0.0001 y ADD = -0.1
# de modo que DN = round((refl + 0.1) * 10000) produzca reflectancias exactas
configurar_mtl_decimal <- function(dir_landsat) {
  mtl <- list.files(dir_landsat, pattern = "_MTL\\.txt$", full.names = TRUE)[1L]
  lin <- readLines(mtl, warn = FALSE, encoding = "UTF-8")
  lin <- gsub(
    "(REFLECTANCE_MULT_BAND_[0-9]+\\s*=\\s*)[0-9.Ee+-]+",
    "\\10.0001",
    lin
  )
  lin <- gsub(
    "(REFLECTANCE_ADD_BAND_[0-9]+\\s*=\\s*)[0-9.Ee+-]+",
    "\\1-0.1",
    lin
  )
  writeLines(lin, mtl, useBytes = TRUE)
  invisible(mtl)
}

dn_desde_refl <- function(refl) {
  ifelse(is.na(refl), 0L, as.integer(round((refl + 0.1) * 10000)))
}

test_that("las trece cuentas hechas a mano coinciden en Sentinel-2 y Landsat OLI", {
  tmp <- tempfile("cuentas_13_")
  dir.create(tmp, recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)

  # Cuentas hechas a mano con azul=0.05, verde=0.08, rojo=0.10, nir=0.40,
  # nir_estrecho=0.40, swir1=0.20, borde_rojo=0.15 y longitudes 655, 865, 1609
  esperados <- c(
    NDVI  = 0.30 / 0.50,
    GNDVI = 0.32 / 0.48,
    SAVI  = 1.5 * 0.30 / 1.0,
    EVI   = 2.5 * 0.30 / 1.625,
    NDMI  = 0.20 / 0.60,
    NDRE  = 0.25 / 0.55,
    NDWI  = -0.32 / 0.48,
    MNDWI = -0.12 / 0.28,
    NDTI  = 0.02 / 0.18,
    NDCI  = 0.05 / 0.25,
    FAI   = 0.40 - (0.10 + 0.10 * 210 / 954),
    MMRI  = ((0.12 / 0.28) - 0.6) / ((0.12 / 0.28) + 0.6),
    MVI   = 0.32 / 0.12
  )

  # 1. Sentinel-2 con longitudes 655, 865 y 1609 en el XML
  s2_dir <- copiar_dir(ruta_esc("s2_511.SAFE"), tmp, "s2_cuentas.SAFE")
  ruta_xml <- file.path(s2_dir, "MTD_MSIL2A.xml")
  xml_txt <- paste(readLines(ruta_xml, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  xml_txt <- sub(">664\\.6<", ">655<", xml_txt)
  xml_txt <- sub(">864\\.7<", ">865<", xml_txt)
  xml_txt <- sub(">1613\\.7<", ">1609<", xml_txt)
  writeLines(xml_txt, ruta_xml, useBytes = TRUE)

  tifs_s2 <- list.files(file.path(s2_dir, "GRANULE"), recursive = TRUE, full.names = TRUE)
  buscar_s2 <- function(pat) tifs_s2[grepl(pat, basename(tifs_s2))][1L]

  reescribir_tif(buscar_s2("_B02_10m\\.tif$"), dn_desde_refl(0.05))
  reescribir_tif(buscar_s2("_B03_10m\\.tif$"), dn_desde_refl(0.08))
  reescribir_tif(buscar_s2("_B04_10m\\.tif$"), dn_desde_refl(0.10))
  reescribir_tif(buscar_s2("_B08_10m\\.tif$"), dn_desde_refl(0.40))

  reescribir_tif(buscar_s2("_B02_20m\\.tif$"), dn_desde_refl(0.05))
  reescribir_tif(buscar_s2("_B03_20m\\.tif$"), dn_desde_refl(0.08))
  reescribir_tif(buscar_s2("_B04_20m\\.tif$"), dn_desde_refl(0.10))
  reescribir_tif(buscar_s2("_B05_20m\\.tif$"), dn_desde_refl(0.15))
  reescribir_tif(buscar_s2("_B8A_20m\\.tif$"), dn_desde_refl(0.40))
  reescribir_tif(buscar_s2("_B11_20m\\.tif$"), dn_desde_refl(0.20))
  reescribir_tif(buscar_s2("_B12_20m\\.tif$"), dn_desde_refl(0.12))
  reescribir_tif(buscar_s2("_SCL_20m\\.tif$"), 4L, datatype = "INT1U")

  esc_s2 <- suppressMessages(leer_escenas(s2_dir))
  expect_identical(esc_s2[[1L]]$meta$longitudes, c(rojo = 655, nir = 865, swir1 = 1609))

  res_s2 <- suppressMessages(calcular_indices(esc_s2, indices = c("todos", "manglares")))[[1L]]
  v10 <- terra::values(res_s2$indices$r10, mat = TRUE)[1L, ]
  v20 <- terra::values(res_s2$indices$r20, mat = TRUE)[1L, ]
  obtenidos_s2 <- c(v10, v20)[names(esperados)]
  expect_equal(obtenidos_s2, esperados, tolerance = 1e-6)

  # 2. Landsat 8 OLI (longitudes nativas 655, 865, 1609; los 11 indices de Landsat)
  oli_dir <- copiar_dir(ruta_esc("oli"), tmp, "oli_cuentas")
  configurar_mtl_decimal(oli_dir)
  reescribir_tif(file.path(oli_dir, "LC08_026047_20230825_SR_B2.TIF"), dn_desde_refl(0.05))
  reescribir_tif(file.path(oli_dir, "LC08_026047_20230825_SR_B3.TIF"), dn_desde_refl(0.08))
  reescribir_tif(file.path(oli_dir, "LC08_026047_20230825_SR_B4.TIF"), dn_desde_refl(0.10))
  reescribir_tif(file.path(oli_dir, "LC08_026047_20230825_SR_B5.TIF"), dn_desde_refl(0.40))
  reescribir_tif(file.path(oli_dir, "LC08_026047_20230825_SR_B6.TIF"), dn_desde_refl(0.20))
  reescribir_tif(file.path(oli_dir, "LC08_026047_20230825_SR_B7.TIF"), dn_desde_refl(0.12))
  reescribir_tif(file.path(oli_dir, "LC08_026047_20230825_QA_PIXEL.TIF"), 21824L)
  reescribir_tif(file.path(oli_dir, "LC08_026047_20230825_QA_RADSAT.TIF"), 0L)

  esc_oli <- suppressMessages(leer_escenas(oli_dir))
  res_oli <- suppressMessages(calcular_indices(esc_oli, indices = c("todos", "manglares")))[[1L]]
  esp_l <- esperados[setdiff(names(esperados), c("NDRE", "NDCI"))]
  v30 <- terra::values(res_oli$indices$r30, mat = TRUE)[1L, ]
  expect_equal(v30[names(esp_l)], esp_l, tolerance = 1e-6)
})

test_that("codigos de estado, prioridad, negativos, EVI fuera de rango, cirro, saturacion por banda y meta$bandas$codigo en OLI, TM y ETM+", {
  tmp <- tempfile("estados_landsat_")
  dir.create(tmp, recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)

  # Poligono en L con caja envolvente identica a la escena 40x40 (500000..501200, 2100000..2101200)
  # pero con una muesca en la esquina superior izquierda que excluye el centro de la celda 1
  # (500015, 2101185) -> celda 1 tiene codigo 0 y las celdas 2..1600 conservan su posicion exacta
  coords_muesca <- rbind(
    c(500030, 2101200),
    c(501200, 2101200),
    c(501200, 2100000),
    c(500000, 2100000),
    c(500000, 2101170),
    c(500030, 2101170),
    c(500030, 2101200)
  )
  pol_parcial <- crear_poligono_utm(coords_muesca)

  # --- OLI ---
  oli_dir <- copiar_dir(ruta_esc("oli"), tmp, "oli_est")
  configurar_mtl_decimal(oli_dir)

  # Celdas en fila 2 (indices 41..58 del recorte completo 40x40; la fila 1 queda fuera del poligono = cod 0):
  # c1 (fila 1, col 1 = idx 1): fuera del poligono Y con nube (QA bit 3 = 8) -> prioridad da codigo 0
  # En fila 2 (idx 41..56):
  # 41: QA bit 0 (fill = 1) -> 11
  # 42: banda rojo DN = 0 (NA) -> 11
  # 43: nube (QA bit 3 = 8) Y reflectancia > 1 (rojo = 1.2) -> prioridad da 12
  # 44: cirro (QA bit 2 = 4) -> en OLI da 12
  # 45: QA_RADSAT bit 5 (32 = SR_B6 = swir1 en OLI): excluye MNDWI (13), NO excluye NDVI ni EVI (1)
  # 46: QA_RADSAT bit 11 (2048 = oclusion de terreno en OLI): excluye todos (13)
  # 47: SR_QA_AEROSOL = 192 (bits 6 y 7 encendidos) -> con excluir_aerosol=TRUE da 14; con FALSE da 1
  # 48: SR_QA_AEROSOL = 128 (solo bit 7, aerosol medio) -> 1 aun con excluir_aerosol=TRUE
  # 49: rojo = 1.2 (> 1) -> 21
  # 50: nir = 0.001, rojo = 0.002 (suma 0.003 < 0.005) -> NDVI da 22
  # 51: EVI con nir = 0.50, rojo = 0.05, azul = 0.20 -> EVI = 3.75 -> 23 en EVI, 1 en NDVI
  # 52: rojo = -0.01, nir = 0.40, azul = 0.05, swir1 = 0.20 -> NDVI = 1 (cod 2), SAVI cod 2, EVI y FAI cod 3
  # 53: rojo = -0.02, nir = -0.01 -> ambas negativas -> 22 en NDVI y en SAVI
  # 54: pixel normal valido -> 1
  n_tot <- 1600L
  azul  <- rep(0.05, n_tot)
  verde <- rep(0.08, n_tot)
  rojo  <- rep(0.10, n_tot)
  nir   <- rep(0.40, n_tot)
  swir1 <- rep(0.20, n_tot)
  swir2 <- rep(0.12, n_tot)
  qa    <- rep(0L, n_tot)
  rads  <- rep(0L, n_tot)
  aer   <- rep(64L, n_tot)

  qa[1L] <- 8L
  qa[41L] <- 1L
  rojo[42L] <- NA_real_
  qa[43L] <- 8L; rojo[43L] <- 1.20
  qa[44L] <- 4L
  rads[45L] <- 32L
  rads[46L] <- 2048L
  aer[47L] <- 192L
  aer[48L] <- 128L
  rojo[49L] <- 1.20
  nir[50L] <- 0.001; rojo[50L] <- 0.002
  nir[51L] <- 0.50; rojo[51L] <- 0.05; azul[51L] <- 0.20
  rojo[52L] <- -0.01; nir[52L] <- 0.40; azul[52L] <- 0.00; swir1[52L] <- 0.20
  rojo[53L] <- -0.02; nir[53L] <- -0.01

  reescribir_tif(file.path(oli_dir, "LC08_026047_20230825_SR_B2.TIF"), dn_desde_refl(azul))
  reescribir_tif(file.path(oli_dir, "LC08_026047_20230825_SR_B3.TIF"), dn_desde_refl(verde))
  reescribir_tif(file.path(oli_dir, "LC08_026047_20230825_SR_B4.TIF"), dn_desde_refl(rojo))
  reescribir_tif(file.path(oli_dir, "LC08_026047_20230825_SR_B5.TIF"), dn_desde_refl(nir))
  reescribir_tif(file.path(oli_dir, "LC08_026047_20230825_SR_B6.TIF"), dn_desde_refl(swir1))
  reescribir_tif(file.path(oli_dir, "LC08_026047_20230825_SR_B7.TIF"), dn_desde_refl(swir2))
  reescribir_tif(file.path(oli_dir, "LC08_026047_20230825_QA_PIXEL.TIF"), qa)
  reescribir_tif(file.path(oli_dir, "LC08_026047_20230825_QA_RADSAT.TIF"), rads)
  reescribir_tif(file.path(oli_dir, "LC08_026047_20230825_SR_QA_AEROSOL.TIF"), aer, datatype = "INT1U")

  esc_oli <- suppressMessages(leer_escenas(oli_dir, poligono = pol_parcial))
  res_oli <- suppressMessages(
    calcular_indices(
      esc_oli,
      indices = c("NDVI", "SAVI", "EVI", "MNDWI", "FAI"),
      excluir_aerosol = TRUE
    )
  )[[1L]]

  est <- terra::values(res_oli$estado$r30, mat = TRUE)
  ind <- terra::values(res_oli$indices$r30, mat = TRUE)
  neg <- as.vector(terra::values(res_oli$negativa$r30))

  # Fuera del poligono + nube -> 0
  expect_identical(unname(est[1L, "NDVI"]), 0)
  expect_true(is.na(ind[1L, "NDVI"]))

  # Codigos 11, 12 (orden sobre >1), 12 (cirro en OLI)
  expect_identical(unname(est[41L, "NDVI"]), 11)
  expect_identical(unname(est[42L, "NDVI"]), 11)
  expect_identical(unname(est[43L, "NDVI"]), 12)
  expect_identical(unname(est[44L, "NDVI"]), 12)

  # Saturacion por banda: SR_B6 (swir1) excluye MNDWI y FAI, pero NO NDVI, SAVI ni EVI
  expect_identical(unname(est[45L, "MNDWI"]), 13)
  expect_identical(unname(est[45L, "FAI"]),   13)
  expect_identical(unname(est[45L, "NDVI"]),   1)
  expect_identical(unname(est[45L, "EVI"]),    1)
  # Bit 11 en OLI excluye todos
  expect_true(all(est[46L, ] == 13))
  # REFL_NEGATIVA en Landsat NO excluye por QA_RADSAT (celda 45 y 46 tienen valor 0, no NA)
  expect_identical(neg[45L], 0)
  expect_identical(neg[46L], 0)

  # Aerosol OLI: 192 (bits 6 y 7) -> 14; 128 -> 1
  expect_identical(unname(est[47L, "NDVI"]), 14)
  expect_identical(unname(est[48L, "NDVI"]),  1)

  # > 1 -> 21; den casi cero -> 22; EVI = 3.75 -> 23
  expect_identical(unname(est[49L, "NDVI"]), 21)
  expect_identical(unname(est[50L, "NDVI"]), 22)
  expect_identical(unname(est[51L, "EVI"]),  23)
  expect_true(is.na(ind[51L, "EVI"]))
  expect_identical(unname(est[51L, "NDVI"]),  1)

  # Negativos: rojo = -0.01, nir = 0.40 -> NDVI = 1 (cod 2), EVI y FAI usan original (cod 3)
  expect_identical(unname(est[52L, "NDVI"]), 2)
  expect_equal(unname(ind[52L, "NDVI"]), 1, tolerance = 1e-6)
  expect_identical(unname(est[52L, "SAVI"]), 2)
  expect_equal(unname(ind[52L, "SAVI"]), 1.5 * 0.40 / (0.40 + 0.5), tolerance = 1e-6)
  expect_identical(unname(est[52L, "EVI"]), 3)
  evi_neg_mano <- 2.5 * (0.40 - (-0.01)) / (0.40 + 6 * (-0.01) - 7.5 * 0.00 + 1)
  expect_equal(unname(ind[52L, "EVI"]), evi_neg_mano, tolerance = 1e-6)
  expect_identical(unname(est[52L, "FAI"]), 3)
  fai_neg_mano <- 0.40 - (-0.01 + (0.20 - (-0.01)) * (865 - 655) / (1609 - 655))
  expect_equal(unname(ind[52L, "FAI"]), fai_neg_mano, tolerance = 1e-6)
  # REFL_NEGATIVA en celda 52: rojo negativo -> bit 4
  expect_identical(neg[52L], 4)

  # Ambas negativas (celda 53): codigo 22 en NDVI y en SAVI; REFL_NEGATIVA = rojo(4) + nir(8) = 12
  expect_identical(unname(est[53L, "NDVI"]), 22)
  expect_identical(unname(est[53L, "SAVI"]), 22)
  expect_identical(neg[53L], 12)
  expect_identical(unname(est[54L, "NDVI"]),  1)

  # Punto C: los bits de QA_RADSAT salen dinamicamente de meta$bandas$codigo (no de tabla fija)
  esc_mod <- esc_oli[[1L]]
  esc_mod$meta$bandas$codigo[esc_mod$meta$bandas$nombre == "rojo"] <- "SR_B6"
  res_mod <- suppressMessages(calcular_indices(esc_mod, indices = "NDVI"))[[1L]]
  # Ahora NDVI revisa el bit 5 (32) que estaba encendido en la celda 45
  expect_identical(unname(terra::values(res_mod$estado$r30)[45L, 1L]), 13)

  # --- TM y ETM+: bit 2 (4) NO excluye; swir1 es SR_B5 (bit 4 = 16); bit 9 (512); opacidad > 0.3 ---
  for (carp in c("tm", "etm")) {
    d_l <- copiar_dir(ruta_esc(carp), tmp, paste0(carp, "_est"))
    configurar_mtl_decimal(d_l)
    pref <- if (carp == "tm") "LT05_026047_20100615" else "LE07_026047_20180720"
    for (nb in c(1:5, 7)) {
      val_b <- switch(as.character(nb), "1" = 0.05, "2" = 0.08, "3" = 0.10, "4" = 0.40, "5" = 0.20, "7" = 0.12)
      reescribir_tif(file.path(d_l, paste0(pref, "_SR_B", nb, ".TIF")), dn_desde_refl(val_b))
    }
    # Celda 1: QA bit 2 (4) -> NO excluye en TM/ETM+ (cod 1)
    # Celda 2: QA_RADSAT bit 4 (16 = SR_B5 = swir1 en TM/ETM+) -> excluye MNDWI (13), NO NDVI (1)
    # Celda 3: QA_RADSAT bit 5 (32 = SR_B6) -> NO excluye MNDWI en TM/ETM+ (1)
    # Celda 4: QA_RADSAT bit 9 (512 = pixel perdido en TM/ETM+) -> excluye ambos (13)
    # Celda 5: opacidad = 300 (0.300 exacto) -> NO excluye (sin tolerancia en > 0.3 -> cod 1)
    # Celda 6: opacidad = 301 (0.301) -> excluye con codigo 14
    # Celda 7: opacidad = -9999 (NA) -> NO excluye con excluir_aerosol = TRUE (cod 1)
    reescribir_tif(file.path(d_l, paste0(pref, "_QA_PIXEL.TIF")), c(4L, 0L, 0L, 0L, 0L, 0L, 0L))
    reescribir_tif(file.path(d_l, paste0(pref, "_QA_RADSAT.TIF")), c(0L, 16L, 32L, 512L, 0L, 0L, 0L))
    reescribir_tif(
      file.path(d_l, paste0(pref, "_SR_ATMOS_OPACITY.TIF")),
      c(100L, 100L, 100L, 100L, 300L, 301L, -9999L),
      datatype = "INT2S"
    )

    esc_l <- suppressMessages(leer_escenas(d_l))
    res_l <- suppressMessages(
      calcular_indices(esc_l, indices = c("NDVI", "MNDWI"), excluir_aerosol = TRUE)
    )[[1L]]
    est_l <- terra::values(res_l$estado$r30, mat = TRUE)

    expect_identical(unname(est_l[1L, "NDVI"]),   1, label = carp)
    expect_identical(unname(est_l[2L, "MNDWI"]), 13, label = carp)
    expect_identical(unname(est_l[2L, "NDVI"]),   1, label = carp)
    expect_identical(unname(est_l[3L, "MNDWI"]),  1, label = carp)
    expect_identical(unname(est_l[4L, "NDVI"]),  13, label = carp)
    expect_identical(unname(est_l[4L, "MNDWI"]), 13, label = carp)
    expect_identical(unname(est_l[5L, "NDVI"]),   1, label = carp)
    expect_identical(unname(est_l[6L, "NDVI"]),  14, label = carp)
    expect_identical(unname(est_l[7L, "NDVI"]),   1, label = carp)
  }
})

test_that("MMRI y MVI dan codigo 22 en cada denominador casi cero y MVI no tiene tope superior", {
  tmp <- tempfile("manglar_den_")
  dir.create(tmp, recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)

  oli_dir <- copiar_dir(ruta_esc("oli"), tmp, "oli_mang")
  configurar_mtl_decimal(oli_dir)

  # Celda 1: MMRI valido y MVI alto (nir=0.80, verde=0.05, swir1=0.06 -> MVI = 0.75/0.01 = 75 > 1)
  # Celda 2: MMRI den1 casi cero (verde=0.002, swir1=0.002 -> suma 0.004 < 0.005; nir=0.4, rojo=0.1)
  # Celda 3: MMRI den2 casi cero (verde=0.20, swir1=0.10; nir=0.002, rojo=0.002 -> suma 0.004 < 0.005)
  # Celda 4: MMRI den3 casi cero (verde=0.20, swir1=0.20 -> MNDWI=0; nir=0.20, rojo=0.20 -> NDVI=0 -> |MNDWI|+|NDVI|=0)
  # Celda 5: MVI den casi cero (verde=0.200, swir1=0.204 -> |swir1-verde|=0.004 < 0.005)
  verde <- c(0.05, 0.002, 0.20,  0.20, 0.200)
  rojo  <- c(0.10, 0.100, 0.002, 0.20, 0.100)
  nir   <- c(0.80, 0.400, 0.002, 0.20, 0.500)
  swir1 <- c(0.06, 0.002, 0.10,  0.20, 0.204)

  reescribir_tif(file.path(oli_dir, "LC08_026047_20230825_SR_B2.TIF"), dn_desde_refl(0.05))
  reescribir_tif(file.path(oli_dir, "LC08_026047_20230825_SR_B3.TIF"), dn_desde_refl(verde))
  reescribir_tif(file.path(oli_dir, "LC08_026047_20230825_SR_B4.TIF"), dn_desde_refl(rojo))
  reescribir_tif(file.path(oli_dir, "LC08_026047_20230825_SR_B5.TIF"), dn_desde_refl(nir))
  reescribir_tif(file.path(oli_dir, "LC08_026047_20230825_SR_B6.TIF"), dn_desde_refl(swir1))
  reescribir_tif(file.path(oli_dir, "LC08_026047_20230825_SR_B7.TIF"), dn_desde_refl(0.10))
  reescribir_tif(file.path(oli_dir, "LC08_026047_20230825_QA_PIXEL.TIF"), 0L)
  reescribir_tif(file.path(oli_dir, "LC08_026047_20230825_QA_RADSAT.TIF"), 0L)

  esc <- suppressMessages(leer_escenas(oli_dir))
  res <- suppressMessages(calcular_indices(esc, indices = "manglares"))[[1L]]
  est <- terra::values(res$estado$r30, mat = TRUE)
  ind <- terra::values(res$indices$r30, mat = TRUE)

  expect_identical(unname(est[1L, "MVI"]), 1)
  expect_equal(unname(ind[1L, "MVI"]), 75, tolerance = 1e-4)

  expect_identical(unname(est[2L, "MMRI"]), 22)
  expect_identical(unname(est[3L, "MMRI"]), 22)
  expect_identical(unname(est[4L, "MMRI"]), 22)
  expect_identical(unname(est[5L, "MVI"]),  22)
})

test_that("Sentinel-2: mascaras SCL/AOT, SCL a 10 m alineada y desfasada 10 m, nir = B8A y bloques de 7 vs 64 filas", {
  tmp <- tempfile("s2_mascaras_")
  dir.create(tmp, recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)

  s2_dir <- copiar_dir(ruta_esc("s2_511.SAFE"), tmp, "s2_masc.SAFE")
  tifs <- list.files(file.path(s2_dir, "GRANULE"), recursive = TRUE, full.names = TRUE)
  buscar_s2 <- function(pat) tifs[grepl(pat, basename(tifs))][1L]

  # Dar valores distintos a 10 m (nir=0.40, rojo=0.10 -> NDVI=0.6) y a 20 m (nir_estrecho=0.30, rojo=0.10 -> NDVI=0.5)
  reescribir_tif(buscar_s2("_B02_10m\\.tif$"), dn_desde_refl(0.05))
  reescribir_tif(buscar_s2("_B03_10m\\.tif$"), dn_desde_refl(0.08))
  reescribir_tif(buscar_s2("_B04_10m\\.tif$"), dn_desde_refl(0.10))
  reescribir_tif(buscar_s2("_B08_10m\\.tif$"), dn_desde_refl(0.40))

  reescribir_tif(buscar_s2("_B02_20m\\.tif$"), dn_desde_refl(0.05))
  reescribir_tif(buscar_s2("_B03_20m\\.tif$"), dn_desde_refl(0.08))
  reescribir_tif(buscar_s2("_B04_20m\\.tif$"), dn_desde_refl(0.10))
  reescribir_tif(buscar_s2("_B05_20m\\.tif$"), dn_desde_refl(-0.01))
  reescribir_tif(buscar_s2("_B8A_20m\\.tif$"), dn_desde_refl(0.30))
  reescribir_tif(buscar_s2("_B11_20m\\.tif$"), dn_desde_refl(0.20))
  reescribir_tif(buscar_s2("_B12_20m\\.tif$"), dn_desde_refl(0.12))

  # Construir SCL 20x20 con patron por coordenadas y clases especificas en la primera fila:
  # col 1: SCL 0 -> 11
  # col 2: SCL 1 -> 13 (y REFL_NEGATIVA queda NA en S2)
  # col 3: SCL 2 -> 12 por defecto, 1 con conservar_sombras = TRUE
  # col 4: SCL 3 -> 12 siempre (sombra de nube)
  # col 5: SCL 7 -> 1 por defecto, 15 con excluir_sin_clasificar = TRUE
  # col 6: SCL 4 con AOT = 300 (0.300 exacto) -> 1
  # col 7: SCL 4 con AOT = 301 (0.301 > 0.3) -> 1 por defecto, 14 con excluir_aerosol = TRUE
  # col 8: SCL 4 con AOT = 0 (NA) -> 1 aun con excluir_aerosol = TRUE
  # resto: alternar 4 y 9 segun (fila + col) %% 3 == 0 para probar el mapeo 20 m -> 10 m desfasado
  mat_scl <- matrix(4L, nrow = 20L, ncol = 20L)
  for (r_i in 2:20) {
    for (c_i in 1:20) {
      if (((r_i + c_i) %% 3L) == 0L) {
        mat_scl[r_i, c_i] <- 9L
      }
    }
  }
  mat_scl[1L, 1:8] <- c(0L, 1L, 2L, 3L, 7L, 4L, 4L, 4L)
  vec_scl <- as.vector(t(mat_scl))

  vec_aot <- rep(150L, 400L)
  vec_aot[1:8] <- c(150L, 150L, 150L, 150L, 150L, 300L, 301L, 0L)

  reescribir_tif(buscar_s2("_SCL_20m\\.tif$"), vec_scl, datatype = "INT1U")
  reescribir_tif(buscar_s2("_AOT_20m\\.tif$"), vec_aot, datatype = "INT2U")

  # 1. Comprobar conservar_sombras, excluir_sin_clasificar y excluir_aerosol en 20 m
  esc_full <- suppressMessages(leer_escenas(s2_dir))
  res_base <- suppressMessages(calcular_indices(esc_full, indices = "NDRE"))[[1L]]
  est_base <- terra::values(res_base$estado$r20, mat = TRUE)[1:8, 1L]
  neg_base <- as.vector(terra::values(res_base$negativa$r20))[1:8]
  # Nota: borde_rojo = -0.01 < 0 -> pixeles validos dan codigo 2 y REFL_NEGATIVA = 32
  expect_identical(unname(est_base), c(11, 13, 12, 12, 2, 2, 2, 2))
  expect_true(is.na(neg_base[1L]))
  expect_true(is.na(neg_base[2L])) # SCL 1 es NA en REFL_NEGATIVA
  expect_identical(neg_base[5L], 32)

  res_opts <- suppressMessages(
    calcular_indices(
      esc_full,
      indices                = "NDRE",
      excluir_aerosol        = TRUE,
      excluir_sin_clasificar = TRUE,
      conservar_sombras      = TRUE
    )
  )[[1L]]
  est_opts <- terra::values(res_opts$estado$r20, mat = TRUE)[1:8, 1L]
  expect_identical(unname(est_opts), c(11, 13, 2, 12, 15, 2, 14, 2))

  # 2. SCL a 10 m con recorte alineado (multiplo de 20 m) y desfasado 10 m en ambos ejes
  r_scl_ref <- esc_full[[1L]]$calidad
  e_s2 <- terra::ext(esc_full[[1L]]$refl$r10)

  pol_alin <- crear_poligono_utm(rect_coords(e_s2$xmin + 20, e_s2$xmax - 20, e_s2$ymin + 20, e_s2$ymax - 20))
  pol_desf <- crear_poligono_utm(rect_coords(e_s2$xmin + 10, e_s2$xmax - 10, e_s2$ymin + 10, e_s2$ymax - 10))

  expect_identical(as.integer(formals(ejecutar_calcular_indices)$max_filas_bloque), 64L)

  for (pol_prueba in list(pol_alin, pol_desf)) {
    esc_p <- suppressMessages(leer_escenas(s2_dir, poligono = pol_prueba))
    res_64 <- suppressMessages(
      calcular_indices(esc_p, indices = c("NDVI", "NDMI"), excluir_aerosol = TRUE)
    )[[1L]]
    res_7 <- suppressMessages(
      ejecutar_calcular_indices(
        esc_p,
        indices          = c("NDVI", "NDMI"),
        excluir_aerosol  = TRUE,
        max_filas_bloque = 7L
      )
    )[[1L]]

    # Bloques de 7 filas vs 64 filas dan exactamente el mismo resultado
    expect_identical(terra::values(res_7$estado$r10),   terra::values(res_64$estado$r10))
    expect_identical(terra::values(res_7$estado$r20),   terra::values(res_64$estado$r20))
    expect_identical(terra::values(res_7$negativa$r10), terra::values(res_64$negativa$r10))
    expect_equal(terra::values(res_7$indices$r10), terra::values(res_64$indices$r10), tolerance = 1e-12)
    expect_identical(res_7$conteo, res_64$conteo)

    # Cuenta hecha por coordenadas directas (xmin=500000, ymax=2100400, paso=20 m)
    r10_out <- res_64$estado$r10
    xy_10 <- terra::xyFromCell(r10_out, seq_len(terra::ncell(r10_out)))
    col_20_mano <- as.integer(floor((xy_10[, 1L] - 500000) / 20)) + 1L
    fila_20_mano <- as.integer(floor((2100400 - xy_10[, 2L]) / 20)) + 1L
    idx_20_mano <- (fila_20_mano - 1L) * 20L + col_20_mano
    scl_esp <- vec_scl[idx_20_mano]
    aot_esp <- vec_aot[idx_20_mano]

    est_esp <- rep(1, length(scl_esp))
    est_esp[scl_esp == 0L] <- 11
    est_esp[scl_esp %in% c(2L, 3L, 8L, 9L, 10L, 11L)] <- 12
    est_esp[scl_esp == 1L] <- 13
    est_esp[est_esp == 1 & aot_esp > 300L] <- 14

    expect_identical(as.numeric(terra::values(r10_out)), est_esp)
  }

  # 3. nir = "B8A": todo sale en r20 (incluido NDTI), no existe r10 y NDVI usa las bandas de 20 m (0.5 en vez de 0.6)
  res_b8a <- suppressMessages(
    calcular_indices(esc_full, indices = c("NDVI", "NDTI", "NDMI"), nir = "B8A")
  )[[1L]]
  expect_identical(names(res_b8a$indices), "r20")
  expect_identical(names(res_b8a$estado), "r20")
  expect_identical(names(res_b8a$negativa), "r20")
  expect_identical(names(res_b8a$indices$r20), c("NDVI", "NDMI", "NDTI"))
  # Celda 6 (col 6 de fila 1, SCL=4): B8A=0.30, B04_20m=0.10 -> NDVI = 0.20/0.40 = 0.5 (no 0.6 de B08)
  expect_equal(unname(terra::values(res_b8a$indices$r20, mat = TRUE)[6L, "NDVI"]), 0.5, tolerance = 1e-6)
  expect_identical(res_b8a$meta$calculo$resolucion, c(NDVI = 20L, NDMI = 20L, NDTI = 20L))
  expect_identical(res_b8a$meta$calculo$bandas$NDVI, c(nir_estrecho = "B8A", rojo = "B04"))

  # 4. Escena sintetica de 80 filas (> 64) para partir en varios bloques tanto con 64 como con 7 filas
  oli_80 <- copiar_dir(ruta_esc("oli"), tmp, "oli_80_filas")
  tifs_80 <- list.files(oli_80, pattern = "\\.TIF$", full.names = TRUE)
  set.seed(42)
  vals_b4 <- sample(c(0L, 6000L, 10000L, 14000L), 800L, replace = TRUE)
  vals_b5 <- sample(c(0L, 8000L, 16000L, 22000L), 800L, replace = TRUE)
  vals_qa <- sample(c(0L, 1L, 8L), 800L, replace = TRUE, prob = c(0.8, 0.1, 0.1))
  for (f80 in tifs_80) {
    r80 <- terra::rast(
      nrows = 80L, ncols = 10L,
      xmin = 500000, xmax = 500300, ymin = 2100000, ymax = 2102400,
      crs = "EPSG:32614"
    )
    nm80 <- basename(f80)
    dt80 <- if (grepl("AEROSOL", nm80)) "INT1U" else "INT2U"
    terra::values(r80) <- if (grepl("_SR_B4\\.TIF$", nm80)) {
      vals_b4
    } else if (grepl("_SR_B5\\.TIF$", nm80)) {
      vals_b5
    } else if (grepl("_QA_PIXEL\\.TIF$", nm80)) {
      vals_qa
    } else if (grepl("_QA_RADSAT\\.TIF$", nm80)) {
      rep(0L, 800L)
    } else if (grepl("AEROSOL", nm80)) {
      rep(64L, 800L)
    } else {
      rep(10000L, 800L)
    }
    f80_tmp <- paste0(f80, ".tmp.tif")
    terra::writeRaster(r80, f80_tmp, overwrite = TRUE, wopt = list(datatype = dt80, progress = 0))
    unlink(f80)
    file.rename(f80_tmp, f80)
  }
  esc_80 <- suppressMessages(leer_escenas(oli_80))
  res_80_64 <- suppressMessages(calcular_indices(esc_80, indices = c("NDVI", "SAVI")))[[1L]]
  res_80_7 <- suppressMessages(
    ejecutar_calcular_indices(esc_80, indices = c("NDVI", "SAVI"), max_filas_bloque = 7L)
  )[[1L]]
  expect_identical(terra::values(res_80_7$estado$r30),   terra::values(res_80_64$estado$r30))
  expect_identical(terra::values(res_80_7$negativa$r30), terra::values(res_80_64$negativa$r30))
  expect_equal(terra::values(res_80_7$indices$r30), terra::values(res_80_64$indices$r30), tolerance = 1e-12)
  expect_identical(res_80_7$conteo, res_80_64$conteo)
})

test_that("Punto A: tolerancia de 1e-9 en denominador minimo valida todas las parejas S2 05.11 que suman 2050 y excluye 2049", {
  tmp <- tempfile("tol_den_")
  dir.create(tmp, recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)

  s2_dir <- copiar_dir(ruta_esc("s2_511.SAFE"), tmp, "s2_tol.SAFE")
  tifs <- list.files(file.path(s2_dir, "GRANULE"), recursive = TRUE, full.names = TRUE)
  buscar_s2 <- function(pat) tifs[grepl(pat, basename(tifs))][1L]

  # 51 parejas (1000..1050) que suman 2050 -> reflectancias suman exactamente 0.005
  dn_a_ok <- 1000L:1050L
  dn_b_ok <- 2050L - dn_a_ok

  # 50 parejas (1000..1049) que suman 2049 -> reflectancias suman 0.0049 (< 0.005)
  dn_a_mal <- 1000L:1049L
  dn_b_mal <- 2049L - dn_a_mal

  # Ademas verificar que > 1 y < 0 NO llevan tolerancia:
  # celda 102: nir = 11000 (1.0 exacto) y rojo = 2000 (0.10) -> valido (codigo 1)
  # celda 103: nir = 11001 (1.0001) y rojo = 2000 (0.10) -> codigo 21
  # celda 104: nir = 5000 (0.40) y rojo = 1000 (0.0 exacto) -> codigo 1 (no negativo)
  # celda 105: nir = 5000 (0.40) y rojo = 999 (-0.0001) -> codigo 2 (negativo)
  vec_nir  <- c(dn_a_ok, dn_a_mal, 11000L, 11001L, 5000L, 5000L)
  vec_rojo <- c(dn_b_ok, dn_b_mal,  2000L,  2000L, 1000L,  999L)

  reescribir_tif(buscar_s2("_B08_10m\\.tif$"), vec_nir)
  reescribir_tif(buscar_s2("_B04_10m\\.tif$"), vec_rojo)
  reescribir_tif(buscar_s2("_SCL_20m\\.tif$"), 4L, datatype = "INT1U")

  esc <- suppressMessages(leer_escenas(s2_dir))
  res <- suppressMessages(calcular_indices(esc, indices = "NDVI"))[[1L]]
  est <- as.vector(terra::values(res$estado$r10))
  ind <- as.vector(terra::values(res$indices$r10))

  expect_true(all(est[1:51] == 1))
  expect_false(anyNA(ind[1:51]))
  expect_true(all(est[52:101] == 22))
  expect_true(all(is.na(ind[52:101])))

  expect_identical(est[102L], 1)
  expect_identical(est[103L], 21)
  expect_identical(est[104L], 1)
  expect_identical(est[105L], 2)
})

test_that("seleccion de indices, NDRE/NDCI en Landsat, conteo exacto, temporales, lotes, puntos B, E, F, G, H, I e inmutabilidad", {
  tmp <- tempfile("lotes_y_errores_")
  dir.create(tmp, recursive = TRUE)
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)

  # Comprobar MD5 de fixtures antes y despues: las imagenes de entrada nunca cambian
  archivos_oli_orig <- list.files(ruta_esc("oli"), full.names = TRUE)
  md5_antes <- tools::md5sum(archivos_oli_orig)

  esc_oli <- suppressMessages(leer_escenas(ruta_esc("oli")))
  esc_s2  <- suppressMessages(leer_escenas(ruta_esc("s2_0511.zip")))

  # 1. Seleccion: "todos" sin manglares; "agua" con NDVI; mezcla, repetidos, minusculas, "vegetacion" con acento
  r_todos_s2 <- suppressMessages(calcular_indices(esc_s2, indices = "todos"))[[1L]]
  expect_identical(
    r_todos_s2$meta$calculo$indices,
    c("NDVI", "GNDVI", "SAVI", "EVI", "NDMI", "NDRE", "NDWI", "MNDWI", "NDTI", "NDCI", "FAI")
  )

  r_agua_s2 <- suppressMessages(calcular_indices(esc_s2, indices = "agua"))[[1L]]
  expect_identical(
    r_agua_s2$meta$calculo$indices,
    c("NDVI", "NDWI", "MNDWI", "NDTI", "NDCI", "FAI")
  )

  r_mezcla <- suppressMessages(
    calcular_indices(esc_s2, indices = c("mvi", "VEGETACI\u00d3N", "ndvi", "MVI"))
  )[[1L]]
  expect_identical(
    r_mezcla$meta$calculo$indices,
    c("NDVI", "GNDVI", "SAVI", "EVI", "NDMI", "NDRE", "MVI")
  )

  expect_error(
    calcular_indices(esc_oli, indices = "NBR"),
    regexp = "NBR.*indices\\(\\)"
  )

  # 2. NDRE y NDCI con Landsat en plural y en singular
  msgs_l <- character(0)
  expect_no_warning(
    res_l_todos <- withCallingHandlers(
      calcular_indices(esc_oli, indices = "todos"),
      message = function(m) {
        msgs_l <<- c(msgs_l, conditionMessage(m))
        invokeRestart("muffleMessage")
      }
    )
  )
  expect_identical(
    sum(grepl("se omiten NDRE y NDCI porque solo existen para Sentinel-2", msgs_l)),
    1L
  )
  expect_identical(
    res_l_todos[[1L]]$meta$calculo$indices,
    c("NDVI", "GNDVI", "SAVI", "EVI", "NDMI", "NDWI", "MNDWI", "NDTI", "FAI")
  )
  expect_true(is.na(res_l_todos[[1L]]$meta$calculo$nir))

  # Singular por familia ("vegetacion" -> solo NDRE; "agua" -> solo NDCI)
  msgs_veg <- character(0)
  expect_no_warning(
    withCallingHandlers(
      calcular_indices(esc_oli, indices = "vegetacion"),
      message = function(m) {
        msgs_veg <<- c(msgs_veg, conditionMessage(m))
        invokeRestart("muffleMessage")
      }
    )
  )
  expect_identical(
    sum(grepl("se omite NDRE porque solo existe para Sentinel-2", msgs_veg)),
    1L
  )

  msgs_agua_l <- character(0)
  expect_no_warning(
    withCallingHandlers(
      calcular_indices(esc_oli, indices = "agua"),
      message = function(m) {
        msgs_agua_l <<- c(msgs_agua_l, conditionMessage(m))
        invokeRestart("muffleMessage")
      }
    )
  )
  expect_identical(
    sum(grepl("se omite NDCI porque solo existe para Sentinel-2", msgs_agua_l)),
    1L
  )

  # Por nombre junto con otro: singular y plural
  expect_warning(
    res_l_mix_1 <- suppressMessages(calcular_indices(esc_oli, indices = c("NDVI", "NDRE"))),
    regexp = "NDRE solo est\u00e1 disponible para Sentinel-2; se omite"
  )
  expect_identical(res_l_mix_1[[1L]]$meta$calculo$indices, "NDVI")

  expect_warning(
    res_l_mix <- suppressMessages(calcular_indices(esc_oli, indices = c("NDVI", "NDRE", "NDCI"))),
    regexp = "NDRE y NDCI solo est\u00e1n disponibles para Sentinel-2; se omiten"
  )
  expect_identical(res_l_mix[[1L]]$meta$calculo$indices, "NDVI")

  # Por nombre solos: singular y plural
  expect_error(
    suppressMessages(calcular_indices(esc_oli, indices = "NDRE")),
    regexp = "NDRE solo est\u00e1 disponible para Sentinel-2"
  )
  expect_error(
    suppressMessages(calcular_indices(esc_oli, indices = c("NDRE", "NDCI"))),
    regexp = "NDRE y NDCI solo est\u00e1n disponibles para Sentinel-2"
  )

  # Argumentos exclusivos de S2 en Landsat informan que no tienen efecto
  msgs_s2_arg <- character(0)
  withCallingHandlers(
    calcular_indices(esc_oli, indices = "NDVI", nir = "B8A", conservar_sombras = TRUE),
    message = function(m) {
      msgs_s2_arg <<- c(msgs_s2_arg, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_true(any(grepl("Ninguna escena es Sentinel-2", msgs_s2_arg)))

  # 3. Invariantes de conteo, mascara de validez, memoria y archivos temporales
  r1 <- res_l_todos[[1L]]
  expect_type(r1$conteo$resolucion, "integer")
  expect_false(any(terra::inMemory(r1$indices$r30)))
  expect_false(any(terra::inMemory(r1$estado$r30)))
  expect_false(any(terra::inMemory(r1$negativa$r30)))

  fuentes_tmp <- unique(c(
    terra::sources(r1$indices$r30),
    terra::sources(r1$estado$r30),
    terra::sources(r1$negativa$r30)
  ))
  expect_true(all(file.exists(fuentes_tmp)))
  expect_length(list.files(tempdir(), pattern = "^resp_masc_"), 0L)

  n_celdas <- terra::ncell(r1$estado$r30)
  for (nm in r1$meta$calculo$indices) {
    sub_c <- r1$conteo[r1$conteo$indice == nm, , drop = FALSE]
    expect_identical(nrow(sub_c), 12L)
    expect_identical(sum(sub_c$pixeles), as.integer(n_celdas))

    v_est <- as.integer(as.vector(terra::values(r1$estado$r30[[nm]])))
    v_ind <- as.vector(terra::values(r1$indices$r30[[nm]]))
    expect_identical(!is.na(v_ind), v_est %in% c(1L, 2L, 3L))

    for (j in seq_len(nrow(sub_c))) {
      cod_j <- sub_c$codigo[j]
      expect_identical(sub_c$pixeles[j], sum(v_est == cod_j))
    }
  }

  # 4. Dos/tres sensores distintos, [.escenas, [.indices_calculados, todas[1:2], todas[[1]], Punto E
  todas_3 <- suppressMessages(
    leer_escenas(c(ruta_esc("tm"), ruta_esc("oli.tar"), ruta_esc("s2_0511.zip")))
  )
  expect_s3_class(todas_3, "escenas")
  expect_s3_class(todas_3[1:2], "escenas")
  expect_s3_class(todas_3[1L], "escenas")
  expect_s3_class(todas_3[-1L], "escenas")
  expect_s3_class(todas_3[names(todas_3)[2L]], "escenas")
  expect_identical(todas_3[], todas_3)

  txt_sub_esc <- paste(utils::capture.output(print(todas_3[1:2])), collapse = "\n")
  expect_match(txt_sub_esc, "^2 escenas abiertas:")
  expect_false(grepl("\\$refl|\\$meta", txt_sub_esc))

  # calcular_indices() sigue aceptando todas[1:2] (clase "escenas") y listas simples de "escena"
  res_3 <- suppressMessages(calcular_indices(todas_3, indices = "NDVI"))
  res_sub_12 <- suppressMessages(calcular_indices(todas_3[1:2], indices = "NDVI"))
  res_lista_12 <- suppressMessages(calcular_indices(unclass(todas_3)[1:2], indices = "NDVI"))
  expect_s3_class(res_sub_12, "indices_calculados")
  expect_identical(names(res_sub_12), names(todas_3)[1:2])
  expect_identical(names(res_lista_12), names(todas_3)[1:2])

  # [.indices_calculados conserva clase e impresion resumida (con terra::plot ajustado al subconjunto)
  expect_s3_class(res_3[1L], "indices_calculados")
  expect_s3_class(res_3[2:3], "indices_calculados")
  expect_s3_class(res_3[names(res_3)[3L]], "indices_calculados")
  expect_identical(res_3[], res_3)

  txt_sub_res <- paste(utils::capture.output(print(res_3[3L])), collapse = "\n")
  expect_match(txt_sub_res, "^1 escena con \u00edndices calculados:")
  expect_match(txt_sub_res, "terra::plot\\(res\\[\\[1\\]\\]\\$indices\\$r10\\$NDVI\\)")
  expect_false(grepl("\\$conteo|\\$calidad", txt_sub_res))

  ambas <- c(unclass(esc_oli), unclass(esc_s2))
  res_ambas <- suppressMessages(calcular_indices(unname(ambas), indices = "NDVI"))
  expect_s3_class(res_ambas, "indices_calculados")
  expect_identical(
    names(res_ambas),
    c(esc_oli[[1L]]$meta$escena, esc_s2[[1L]]$meta$escena)
  )

  res_sub1 <- suppressMessages(calcular_indices(esc_oli[1L], indices = "NDVI"))
  res_elem1 <- suppressMessages(calcular_indices(esc_oli[[1L]], indices = "NDVI"))
  expect_identical(names(res_sub1), esc_oli[[1L]]$meta$escena)
  expect_identical(names(res_elem1), esc_oli[[1L]]$meta$escena)

  # Escena repetida: informa y calcula una sola vez
  msgs_rep <- character(0)
  res_rep <- withCallingHandlers(
    calcular_indices(list(esc_oli[[1L]], esc_oli[[1L]]), indices = "NDVI"),
    message = function(m) {
      msgs_rep <<- c(msgs_rep, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_true(any(grepl("repetida.*una sola vez", msgs_rep)))
  expect_length(res_rep, 1L)

  # print.indices_calculados() muestra escenas, resolucion, porcentaje y terra::plot existente
  txt_print <- paste(utils::capture.output(print(res_ambas)), collapse = "\n")
  expect_match(txt_print, "2 escenas con \u00edndices calculados")
  expect_match(txt_print, "NDVI \\(30 m\\):")
  expect_match(txt_print, "NDVI \\(10 m\\):")
  expect_match(txt_print, "terra::plot\\(res\\[\\[1\\]\\]\\$indices\\$r30\\$NDVI\\)")
  expect_match(txt_print, "cambia \"res\" por el nombre", fixed = TRUE)

  # 5. Punto F: poligono con centro de 10 m (500005, 2100005) y ningun centro de 20 m (500010, 2100010)
  pol_10_solo <- crear_poligono_utm(rect_coords(500001, 500009, 2100001, 2100009))
  expect_warning(
    esc_s2_peq <- suppressMessages(leer_escenas(ruta_esc("s2_511.SAFE"), poligono = pol_10_solo)),
    regexp = "20 m"
  )
  expect_warning(
    res_peq <- suppressMessages(calcular_indices(esc_s2_peq, indices = c("NDVI", "NDMI"))),
    regexp = "demasiado peque\u00f1o.*20 m"
  )
  expect_true(all(as.vector(terra::values(res_peq[[1L]]$estado$r20)) == 0))
  txt_peq <- paste(utils::capture.output(print(res_peq)), collapse = "\n")
  expect_false(grepl("NaN|Inf|NA", txt_peq))
  expect_match(txt_peq, "NDMI \\(20 m\\): 0\\.0 %")

  # 6. Escena sin capa de aerosol con excluir_aerosol = TRUE: avisa y calcula
  tm_sin_aer <- copiar_dir(ruta_esc("tm"), tmp, "tm_sin_aer")
  unlink(file.path(tm_sin_aer, "LT05_026047_20100615_SR_ATMOS_OPACITY.TIF"))
  esc_sin_aer <- suppressWarnings(suppressMessages(leer_escenas(tm_sin_aer)))
  expect_null(esc_sin_aer[[1L]]$aerosol)
  expect_warning(
    res_sin_aer <- suppressMessages(
      calcular_indices(esc_sin_aer, indices = "NDVI", excluir_aerosol = TRUE)
    ),
    regexp = "no trae capa de aerosol"
  )
  expect_length(res_sin_aer, 1L)

  # 7. Indice sin ningun pixel valido: avisa cual y el motivo mas frecuente en palabras
  oli_nub <- copiar_dir(ruta_esc("oli"), tmp, "oli_nublado")
  reescribir_tif(file.path(oli_nub, "LC08_026047_20230825_QA_PIXEL.TIF"), 8L)
  esc_nub <- suppressMessages(leer_escenas(oli_nub))
  expect_warning(
    suppressMessages(calcular_indices(esc_nub, indices = "NDVI")),
    regexp = "NDVI.*sin ning\u00fan p\u00edxel v\u00e1lido.*nubes"
  )

  # 8. Punto G, una escena danada entre dos y limpieza de temporales al fallar (Puntos H e I)
  tar_borrado <- file.path(tmp, "copia_oli.tar")
  file.copy(ruta_esc("oli.tar"), tar_borrado)
  esc_tar_b <- suppressMessages(leer_escenas(tar_borrado))
  unlink(tar_borrado)

  tmp_antes_fallo <- sort(list.files(tempdir(), pattern = "^resp_(ind|est|neg|masc)_"))
  expect_error(
    suppressMessages(calcular_indices(esc_tar_b, indices = "NDVI")),
    regexp = "se movi\u00f3 o se borr\u00f3.*leer_escenas\\(\\)"
  )
  tmp_despues_fallo <- sort(list.files(tempdir(), pattern = "^resp_(ind|est|neg|masc)_"))
  expect_identical(tmp_despues_fallo, tmp_antes_fallo)

  # Una danada entre dos: avisa y devuelve la sana
  expect_warning(
    res_una_sana <- suppressMessages(
      calcular_indices(list(esc_tar_b[[1L]], esc_s2[[1L]]), indices = "NDVI")
    ),
    regexp = "No se pudieron calcular"
  )
  expect_length(res_una_sana, 1L)
  expect_identical(names(res_una_sana), esc_s2[[1L]]$meta$escena)

  # Si falla a mitad de una escena (por ejemplo en r20 despues de escribir r10), limpia r10 tambien
  esc_s2_rota <- esc_s2[[1L]]
  esc_s2_rota$refl$r20 <- NULL
  antes_rota <- sort(list.files(tempdir(), pattern = "^resp_(ind|est|neg|masc)_"))
  expect_error(
    suppressMessages(calcular_indices(esc_s2_rota, indices = c("NDVI", "NDMI"))),
    regexp = "r20"
  )
  despues_rota <- sort(list.files(tempdir(), pattern = "^resp_(ind|est|neg|masc)_"))
  expect_identical(despues_rota, antes_rota)

  # 9. Punto B: objetos provenientes de otra sesion (saveRDS / readRDS)
  f_rds_esc <- tempfile(fileext = ".rds")
  f_rds_res <- tempfile(fileext = ".rds")
  on.exit(unlink(c(f_rds_esc, f_rds_res), force = TRUE), add = TRUE)

  saveRDS(esc_oli, f_rds_esc)
  esc_otra_sesion <- readRDS(f_rds_esc)
  err_b <- tryCatch(calcular_indices(esc_otra_sesion), error = function(e) conditionMessage(e))
  expect_match(err_b, "otra sesi\u00f3n de R.*leer_escenas\\(\\)")
  expect_false(grepl("NULL value passed|symbol address", err_b, ignore.case = TRUE))

  saveRDS(res_ambas, f_rds_res)
  res_otra_sesion <- readRDS(f_rds_res)
  txt_b <- paste(utils::capture.output(print(res_otra_sesion)), collapse = "\n")
  expect_match(txt_b, "otra sesi\u00f3n de R")
  expect_false(grepl("NULL value passed|symbol address", txt_b, ignore.case = TRUE))

  # 10. Errores claros: sin argumento obligatorio (4 lineas), tabla de buscar_escenas() y ruta de texto
  cond_sin <- tryCatch(calcular_indices(), error = function(e) e)
  expect_null(conditionCall(cond_sin))
  lineas_4 <- strsplit(conditionMessage(cond_sin), "\n", fixed = TRUE)[[1L]]
  expect_length(lineas_4, 4L)
  expect_match(lineas_4[1L], "escenas")
  expect_match(lineas_4[2L], "^Estructura: calcular_indices\\(escenas, indices = \"todos\"")
  expect_match(lineas_4[3L], "^Ejemplo: calcular_indices\\(")
  expect_identical(lineas_4[4L], "Para ver la ayuda completa: ?calcular_indices")

  tb_busq <- suppressMessages(buscar_escenas(ruta_esc("oli")))
  expect_error(
    calcular_indices(tb_busq),
    regexp = "tabla.*leer_escenas\\(\\)"
  )
  expect_error(
    calcular_indices(ruta_esc("oli")),
    regexp = "ruta.*leer_escenas\\(\\)"
  )

  # 11. Punto I: interrupcion con Esc (condicion "interrupt") en medio de un lote cierra y limpia temporales
  antes_int <- sort(list.files(tempdir(), pattern = "^resp_(ind|est|neg|masc)_"))
  interrumpido <- FALSE
  tryCatch(
    withCallingHandlers(
      calcular_indices(list(esc_oli[[1L]], esc_s2[[1L]]), indices = "NDVI"),
      message = function(m) {
        if (grepl("Calculando 2 de 2", conditionMessage(m))) {
          signalCondition(structure(list(message = "Esc"), class = c("interrupt", "condition")))
          invokeRestart("abort")
        }
        invokeRestart("muffleMessage")
      }
    ),
    interrupt = function(i) {
      interrumpido <<- TRUE
    }
  )
  expect_true(interrumpido)
  despues_int <- sort(list.files(tempdir(), pattern = "^resp_(ind|est|neg|masc)_"))
  expect_identical(despues_int, antes_int)

  # Las imagenes de entrada permanecen intactas
  expect_identical(tools::md5sum(archivos_oli_orig), md5_antes)
})

test_that("carpeta_temporal crea t_XXXX, acepta espacios y acentos, da los mismos valores que NULL, limpia al fallar y desaparece al cerrar otro proceso de R sin tocar archivos del usuario", {
  raiz <- tempfile("carp_tmp_prueba_")
  dir.create(raiz, recursive = TRUE)
  on.exit(unlink(raiz, recursive = TRUE, force = TRUE), add = TRUE)

  # Ruta que aun NO existe, con espacios y acentos, para comprobar que la crea
  dir_usr <- file.path(raiz, "Disco externo \u00e1rea", "temporales c\u00e1lculo 2026")
  expect_false(dir.exists(dir_usr))

  pol <- crear_poligono_utm(rect_coords(500060, 500360, 2100060, 2100360))
  esc_oli <- suppressMessages(leer_escenas(ruta_esc("oli"), poligono = pol))

  # 1. Con carpeta_temporal: crea dir_usr y t_XXXX, informa una vez y deja los .tif ahi (ninguno nuevo en tempdir())
  antes_sys_tmp <- sort(list.files(tempdir(), pattern = "^resp_(ind|est|neg|masc)_"))
  msgs_ct <- character(0)
  res_ct <- withCallingHandlers(
    calcular_indices(esc_oli, indices = c("NDVI", "MNDWI"), carpeta_temporal = dir_usr),
    message = function(m) {
      msgs_ct <<- c(msgs_ct, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  despues_sys_tmp <- sort(list.files(tempdir(), pattern = "^resp_(ind|est|neg|masc)_"))
  expect_identical(despues_sys_tmp, antes_sys_tmp)
  expect_true(dir.exists(dir_usr))

  subdirs_t <- list.dirs(dir_usr, recursive = FALSE, full.names = TRUE)
  expect_length(subdirs_t, 1L)
  expect_match(basename(subdirs_t[1L]), "^t_[0-9a-f]{4}$")

  # Informa exactamente una vez donde quedaron los temporales y que se borran al cerrar R
  msgs_ubic <- msgs_ct[grepl("Archivos temporales.*cerrar R", msgs_ct)]
  expect_length(msgs_ubic, 1L)
  expect_true(grepl(basename(subdirs_t[1L]), msgs_ubic[1L], fixed = TRUE))

  # Los 3 GeoTIFF (indices, estado, negativa) estan dentro de t_XXXX y la mascara del poligono ya se borro
  tifs_en_t <- list.files(subdirs_t[1L], full.names = TRUE)
  expect_length(tifs_en_t, 3L)
  expect_false(any(grepl("^resp_masc_", basename(tifs_en_t))))
  fuentes_ct <- normalizePath(
    unique(c(
      terra::sources(res_ct[[1L]]$indices$r30),
      terra::sources(res_ct[[1L]]$estado$r30),
      terra::sources(res_ct[[1L]]$negativa$r30)
    )),
    winslash = "/",
    mustWork = TRUE
  )
  expect_setequal(fuentes_ct, normalizePath(tifs_en_t, winslash = "/", mustWork = TRUE))

  # Valores identicos a carpeta_temporal = NULL
  res_null <- suppressMessages(
    calcular_indices(esc_oli, indices = c("NDVI", "MNDWI"), carpeta_temporal = NULL)
  )
  expect_equal(
    terra::values(res_ct[[1L]]$indices$r30),
    terra::values(res_null[[1L]]$indices$r30),
    tolerance = 1e-12
  )
  expect_identical(
    terra::values(res_ct[[1L]]$estado$r30),
    terra::values(res_null[[1L]]$estado$r30)
  )
  expect_identical(
    terra::values(res_ct[[1L]]$negativa$r30),
    terra::values(res_null[[1L]]$negativa$r30)
  )
  expect_identical(res_ct[[1L]]$conteo, res_null[[1L]]$conteo)

  # 2. Colocar archivos propios del usuario en dir_usr y provocar un fallo: no queda ninguna nueva t_XXXX
  archivo_usuario <- file.path(dir_usr, "mis_notas_importantes.txt")
  sub_usuario <- file.path(dir_usr, "t_usuario_no_borrar")
  dir.create(sub_usuario)
  archivo_sub_usr <- file.path(sub_usuario, "datos.csv")
  writeLines("conservar", archivo_usuario)
  writeLines("id,valor\n1,10", archivo_sub_usr)

  entradas_antes_fallo <- sort(list.files(dir_usr, all.files = TRUE, no.. = TRUE))
  expect_error(
    suppressMessages(
      calcular_indices(esc_oli, indices = "NDRE", carpeta_temporal = dir_usr)
    ),
    regexp = "NDRE solo est\u00e1 disponible"
  )
  entradas_despues_fallo <- sort(list.files(dir_usr, all.files = TRUE, no.. = TRUE))
  expect_identical(entradas_despues_fallo, entradas_antes_fallo)

  # Error claro si carpeta_temporal apunta a un archivo existente en vez de carpeta
  expect_error(
    calcular_indices(esc_oli, indices = "NDVI", carpeta_temporal = archivo_usuario),
    regexp = "es un archivo, no una carpeta"
  )

  # 3. Proceso de R aparte: durante la sesion existe t_XXXX con sus .tif; al terminar R,
  #    t_XXXX desaparece sola y los demas archivos del usuario en esa carpeta siguen intactos
  dir_proc <- file.path(raiz, "Carpeta sesi\u00f3n externa")
  dir.create(dir_proc, recursive = TRUE)
  f_intacto_1 <- file.path(dir_proc, "tesis_avance.txt")
  dir_intacto_2 <- file.path(dir_proc, "subcarpeta_usuario")
  dir.create(dir_intacto_2)
  f_intacto_2 <- file.path(dir_intacto_2, "tabla.csv")
  writeLines("texto del usuario", f_intacto_1)
  writeLines("a,b\n1,2", f_intacto_2)

  f_reporte <- tempfile(pattern = "rep_subproc_", fileext = ".txt")
  f_script <- tempfile(pattern = "run_subproc_", fileext = ".R")
  on.exit(unlink(c(f_reporte, f_script), force = TRUE), add = TRUE)

  es_instalado <- nzchar(system.file("Meta", "package.rds", package = "Respectrales"))
  dir_codigo_r <- normalizePath(
    system.file("R", package = "Respectrales"),
    winslash = "/",
    mustWork = TRUE
  )
  ruta_oli_abs <- normalizePath(ruta_esc("oli"), winslash = "/", mustWork = TRUE)
  dir_proc_abs <- normalizePath(dir_proc, winslash = "/", mustWork = TRUE)
  f_rep_abs <- gsub("\\\\", "/", f_reporte)
  libs_txt <- paste(deparse(.libPaths()), collapse = " ")

  lineas_script <- c(
    paste0(".libPaths(", libs_txt, ")"),
    if (es_instalado) {
      "library(Respectrales)"
    } else {
      c(
        paste0("archivos_r <- list.files(", deparse(dir_codigo_r), ", pattern = '\\\\.[Rr]$', full.names = TRUE)"),
        "for (f in archivos_r) source(f, encoding = 'UTF-8')"
      )
    },
    paste0("esc <- suppressMessages(leer_escenas(", deparse(ruta_oli_abs), "))"),
    paste0("res <- suppressMessages(calcular_indices(esc, indices = 'NDVI', carpeta_temporal = ", deparse(dir_proc_abs), "))"),
    "f_tif <- terra::sources(res[[1L]]$indices$r30)[1L]",
    "dir_t <- normalizePath(dirname(f_tif), winslash = '/', mustWork = TRUE)",
    "gc()",
    "stopifnot(dir.exists(dir_t), file.exists(f_tif), grepl('^t_[0-9a-f]{4}$', basename(dir_t)))",
    paste0("writeLines(dir_t, ", deparse(f_rep_abs), ")")
  )
  writeLines(lineas_script, f_script, useBytes = TRUE)

  rscript_bin <- file.path(
    R.home("bin"),
    if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript"
  )
  estado_sub <- system2(rscript_bin, shQuote(f_script), stdout = TRUE, stderr = TRUE)
  cod_salida <- attr(estado_sub, "status")
  expect_true(is.null(cod_salida) || identical(as.integer(cod_salida), 0L))
  expect_true(file.exists(f_reporte))

  dir_t_hijo <- readLines(f_reporte, warn = FALSE, encoding = "UTF-8")[1L]
  expect_match(basename(dir_t_hijo), "^t_[0-9a-f]{4}$")
  # Al cerrarse el proceso hijo de R, t_XXXX desaparecio:
  expect_false(dir.exists(dir_t_hijo))
  # Y los archivos y subcarpetas del usuario siguen intactos:
  expect_true(file.exists(f_intacto_1))
  expect_identical(readLines(f_intacto_1, warn = FALSE), "texto del usuario")
  expect_true(file.exists(f_intacto_2))
  expect_identical(readLines(f_intacto_2, warn = FALSE), c("a,b", "1,2"))
})

test_that("carpeta_temporal informa de t_XXXX de otra sesion sin borrarlas y no confunde carpetas del usuario", {
  base <- tempfile("olvidados_")
  dir.create(base)
  on.exit(unlink(base, recursive = TRUE, force = TRUE), add = TRUE)

  olvidada <- file.path(base, "t_a974")
  mixta <- file.path(base, "t_beef")
  vacia <- file.path(base, "t_0000")
  for (d in c(olvidada, mixta, vacia)) dir.create(d)
  f_olvidado <- file.path(olvidada, "resp_ind_30m_a9745f.tif")
  writeBin(raw(2e6), f_olvidado)
  writeBin(raw(10), file.path(mixta, "resp_ind_30m_1.tif"))
  writeLines("mio", file.path(mixta, "notas.txt"))

  esc <- suppressMessages(leer_escenas(ruta_esc("oli")))
  reunir <- function() {
    msgs <- character(0)
    withCallingHandlers(
      calcular_indices(esc, indices = "NDVI", carpeta_temporal = base),
      message = function(m) {
        msgs <<- c(msgs, conditionMessage(m))
        invokeRestart("muffleMessage")
      }
    )
    msgs[grepl("otra sesi\u00f3n de R", msgs)]
  }

  primero <- reunir()
  expect_length(primero, 1L)
  expect_match(primero, "t_a974 (2.0 MB)", fixed = TRUE)
  expect_false(grepl("t_beef|t_0000", primero))
  expect_true(file.exists(f_olvidado))

  # La carpeta creada por esta misma sesion no se reporta en la segunda llamada
  expect_identical(reunir(), primero)

  unlink(olvidada, recursive = TRUE)
  expect_length(reunir(), 0L)
})
