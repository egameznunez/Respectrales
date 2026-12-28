# Crea las imágenes de ejemplo que se instalan con el paquete (inst/ejemplos).
# Son INVENTADAS: un paisaje dibujado con cuentas, no son imágenes satelitales.
# Se corre a mano desde la carpeta del paquete: Rscript data-raw/ejemplos.R
suppressPackageStartupMessages(library(terra))
set.seed(2027)
destino <- normalizePath("inst/ejemplos", mustWork = TRUE)
unlink(list.files(destino, "[.](tar|zip|gpkg)$", full.names = TRUE))
crs_ej <- "EPSG:32614"
x0 <- 500000; y0 <- 2100000; lado <- 3600

# --- Paisaje a 10 m: 1 bosque, 2 pastizal, 3 cultivo, 4 suelo, 5 ciudad, 6 agua, 7 quemado
base <- rast(xmin = x0, xmax = x0 + lado, ymin = y0, ymax = y0 + lado,
             resolution = 10, crs = crs_ej, vals = 0)
suave <- function(ventana, factor = 6) {
  g <- aggregate(base, factor); values(g) <- rnorm(ncell(g))
  g <- focal(g, ventana, mean, na.rm = TRUE, expand = TRUE)
  g <- resample(g, base, "bilinear"); g <- focal(g, 3, mean, na.rm = TRUE, na.policy = "only")
  (g - global(g, "mean", na.rm = TRUE)[1, 1]) / global(g, "sd", na.rm = TRUE)[1, 1]
}
relieve <- suave(15); textura <- suave(5, 3)
X <- (init(base, "x") - x0) / lado; Y <- (init(base, "y") - y0) / lado
dist_lago <- sqrt(((X - 0.36) / 1.25)^2 + ((Y - 0.40) / 0.85)^2) + 0.018 * relieve

paisaje <- function(radio_lago, quemado = FALSE) {
  p <- base; values(p) <- 2
  p <- ifel(Y + 0.05 * relieve > 0.68, 1, p)
  parcelas <- (floor(X * 14) + floor(Y * 18)) %% 3
  p <- ifel(X > 0.60 & Y < 0.62 & Y > 0.30, ifel(parcelas == 0, 4, 3), p)
  ciudad <- sqrt((X - 0.78)^2 + (Y - 0.14)^2) + 0.012 * relieve < 0.15
  p <- ifel(ciudad, 5, p)
  if (quemado) p <- ifel(sqrt((X - 0.72)^2 + (Y - 0.86)^2) + 0.015 * relieve < 0.10, 7, p)
  p <- ifel(dist_lago < radio_lago + 0.02, 4, p)
  ifel(dist_lago < radio_lago, 6, p)
}
# Reflectancia de cada cubierta: azul, verde, rojo, borde rojo, nir, swir1, swir2
firmas <- rbind(
  bosque  = c(.025, .050, .030, .090, .340, .150, .065),
  pasto   = c(.045, .080, .075, .140, .270, .240, .140),
  cultivo = c(.035, .085, .040, .130, .430, .200, .095),
  suelo   = c(.090, .130, .170, .200, .240, .310, .260),
  ciudad  = c(.120, .140, .155, .170, .200, .230, .210),
  agua    = c(.060, .070, .045, .035, .020, .008, .004),
  quemado = c(.035, .045, .055, .070, .095, .190, .220))
colnames(firmas) <- c("azul", "verde", "rojo", "borde", "nir", "swir1", "swir2")

nube <- function(cx, cy, r) sqrt((X - cx)^2 + (Y - cy)^2) + 0.02 * textura < r
escena <- function(radio_lago, verdor, quemado = FALSE, cx = NULL, cy = NULL, r = 0) {
  p <- paisaje(radio_lago, quemado)
  bandas <- lapply(colnames(firmas), function(b) {
    v <- classify(p, cbind(1:7, firmas[, b]))
    planta <- p <= 3
    f <- if (b %in% c("nir", "borde")) verdor else if (b %in% c("rojo", "swir1", "swir2")) 2 - verdor else 1
    v <- ifel(planta, v * f * (1 + 0.07 * textura), v * (1 + 0.05 * textura))
    ifel(p == 5, v * (1 + 0.25 * ((floor(X * 60) + floor(Y * 60)) %% 2 - 0.5)), v)
  })
  n <- s <- base * 0; values(n) <- 0; values(s) <- 0
  if (r > 0) {
    n <- ifel(nube(cx, cy, r), 1, 0)
    s <- ifel(nube(cx + 0.07, cy - 0.07, r) & n == 0, 1, 0)
    bandas <- lapply(bandas, function(b) ifel(n == 1, 0.55 + 0.05 * textura, ifel(s == 1, b * 0.45, b)))
  }
  names(bandas) <- colnames(firmas)
  list(bandas = bandas, nube = n, sombra = s, agua = p == 6)
}
escribir <- function(r, archivo, tipo = "INT2U") {
  writeRaster(r, archivo, datatype = tipo, NAflag = if (tipo == "INT2U") 0 else NA,
              gdal = c("COMPRESS=DEFLATE", "PREDICTOR=2", "ZLEVEL=9"), overwrite = TRUE)
  unlink(paste0(archivo, ".aux.xml"))
}
en_carpeta <- function(carpeta, expr) { a <- setwd(carpeta); on.exit(setwd(a)); force(expr) }

# --- Landsat: un .tar como los de EarthExplorer
landsat <- function(mision, fecha, esc, zona = "999999") {
  etm <- mision == 7
  id <- sprintf("L%s%02d_L2SP_%s_%s_%s_02_T1", if (etm) "E" else "C", mision, zona,
                format(fecha, "%Y%m%d"), format(fecha + 9, "%Y%m%d"))
  tmp <- tempfile("l"); dir.create(tmp)
  num <- if (etm) c(1, 2, 3, 4, 5, 7) else 2:7
  usar <- c("azul", "verde", "rojo", "nir", "swir1", "swir2")
  for (i in 1:6) {
    r <- aggregate(esc$bandas[[usar[i]]], 3, mean)
    # Landsat 7 ve el rojo y el infrarrojo un poco distinto que Landsat 8 y 9
    if (etm) r <- r * c(1.02, 1.02, 1.05, 0.95, 1.01, 1.03)[i]
    dn <- round((r + 0.2) / 2.75e-05 / 40) * 40
    escribir(dn, file.path(tmp, sprintf("%s_SR_B%d.TIF", id, num[i])))
  }
  n <- aggregate(esc$nube, 3, max); s <- aggregate(esc$sombra, 3, max)
  w <- aggregate(esc$agua, 3, "modal")
  qa <- ifel(n == 1, 22280, ifel(s == 1, 23888, ifel(w == 1, 21952, 21824)))
  if (etm) qa <- ifel(n == 1, 5896, ifel(s == 1, 7440, ifel(w == 1, 5504, 5440)))
  escribir(qa, file.path(tmp, paste0(id, "_QA_PIXEL.TIF")))
  sat <- n * 0
  writeRaster(sat, file.path(tmp, paste0(id, "_QA_RADSAT.TIF")), datatype = "INT2U",
              NAflag = NA, gdal = "COMPRESS=DEFLATE", overwrite = TRUE)
  if (etm) {
    op <- round((0.12 + 0.02 * aggregate(textura, 3)) * 1000)
    writeRaster(op, file.path(tmp, paste0(id, "_SR_ATMOS_OPACITY.TIF")), datatype = "INT2S",
                gdal = "COMPRESS=DEFLATE", overwrite = TRUE)
  } else {
    escribir(ifel(n == 1, 224, ifel(w == 1, 100, 96)),
             file.path(tmp, paste0(id, "_SR_QA_AEROSOL.TIF")), "INT1U")
  }
  aer <- if (etm) sprintf('FILE_NAME_ATMOSPHERIC_OPACITY = "%s_SR_ATMOS_OPACITY.TIF"', id) else
    sprintf('FILE_NAME_QUALITY_L2_AEROSOL = "%s_SR_QA_AEROSOL.TIF"', id)
  mtl <- c("GROUP = LANDSAT_METADATA_FILE", "  GROUP = PRODUCT_CONTENTS",
    '    ORIGIN = "Imagen inventada de ejemplo de Respectrales"',
    sprintf('    LANDSAT_PRODUCT_ID = "%s"', id), '    PROCESSING_LEVEL = "L2SP"',
    "    COLLECTION_NUMBER = 02", '    COLLECTION_CATEGORY = "T1"',
    sprintf('    FILE_NAME_BAND_%d = "%s_SR_B%d.TIF"', num, id, num), paste0("    ", aer),
    sprintf('    FILE_NAME_QUALITY_L1_PIXEL = "%s_QA_PIXEL.TIF"', id),
    sprintf('    FILE_NAME_QUALITY_L1_RADIOMETRIC_SATURATION = "%s_QA_RADSAT.TIF"', id),
    "  END_GROUP = PRODUCT_CONTENTS", "  GROUP = IMAGE_ATTRIBUTES",
    sprintf('    SPACECRAFT_ID = "LANDSAT_%d"', mision),
    sprintf('    SENSOR_ID = "%s"', if (etm) "ETM" else "OLI_TIRS"),
    sprintf("    WRS_PATH = %d", as.integer(substr(zona, 1, 3))),
    sprintf("    WRS_ROW = %d", as.integer(substr(zona, 4, 6))),
    sprintf("    DATE_ACQUIRED = %s", fecha), "  END_GROUP = IMAGE_ATTRIBUTES",
    "  GROUP = LEVEL2_SURFACE_REFLECTANCE_PARAMETERS",
    sprintf("    REFLECTANCE_MULT_BAND_%d = 2.75e-05", num),
    sprintf("    REFLECTANCE_ADD_BAND_%d = -0.2", num),
    "  END_GROUP = LEVEL2_SURFACE_REFLECTANCE_PARAMETERS",
    "END_GROUP = LANDSAT_METADATA_FILE", "END")
  writeLines(mtl, file.path(tmp, paste0(id, "_MTL.txt")))
  en_carpeta(tmp, utils::tar(file.path(destino, paste0(id, ".tar")), files = list.files("."), tar = "internal"))
}

# --- Sentinel-2: un .zip como los de Copernicus
sentinel <- function(fecha, esc, tesela = "99ZZZ") {
  dia <- format(fecha, "%Y%m%d")
  safe <- sprintf("S2B_MSIL2A_%sT170000_N0511_R069_T%s_%sT210000.SAFE", dia, tesela, dia)
  tmp <- tempfile("s"); img <- file.path(tmp, safe, "GRANULE", sprintf("L2A_T%s_A000000_%sT170000", tesela, dia), "IMG_DATA")
  dir.create(file.path(img, "R10m"), recursive = TRUE); dir.create(file.path(img, "R20m"))
  pre <- sprintf("T%s_%sT170000", tesela, dia)
  dn <- function(r) round((r * 10000 + 1000) / 15) * 15
  for (b in list(c("B02", "azul"), c("B03", "verde"), c("B04", "rojo"), c("B08", "nir")))
    escribir(dn(esc$bandas[[b[2]]]), file.path(img, "R10m", sprintf("%s_%s_10m.tif", pre, b[1])))
  for (b in list(c("B02", "azul"), c("B03", "verde"), c("B04", "rojo"), c("B05", "borde"),
                 c("B8A", "nir"), c("B11", "swir1"), c("B12", "swir2")))
    escribir(dn(aggregate(esc$bandas[[b[2]]], 2)), file.path(img, "R20m", sprintf("%s_%s_20m.tif", pre, b[1])))
  n <- aggregate(esc$nube, 2, max); s <- aggregate(esc$sombra, 2, max); w <- aggregate(esc$agua, 2, "modal")
  ndvi <- aggregate((esc$bandas$nir - esc$bandas$rojo) / (esc$bandas$nir + esc$bandas$rojo), 2)
  escribir(ifel(n == 1, 9, ifel(s == 1, 3, ifel(w == 1, 6, ifel(ndvi > 0.4, 4, 5)))),
           file.path(img, "R20m", paste0(pre, "_SCL_20m.tif")), "INT1U")
  escribir(round(120 + 15 * aggregate(textura, 2)), file.path(img, "R20m", paste0(pre, "_AOT_20m.tif")))
  xml <- readLines("tests/testthat/fixtures/esc/s2_511.SAFE/MTD_MSIL2A.xml")
  xml <- gsub("(<PRODUCT_URI>)[^<]*", paste0("\\1", safe), xml)
  xml <- gsub("(<PRODUCT_START_TIME>)[^<]*", paste0("\\1", fecha, "T17:00:00.000Z"), xml)
  xml <- gsub("(<SPACECRAFT_NAME>)[^<]*", "\\1Sentinel-2B", xml)
  writeLines(xml, file.path(tmp, safe, "MTD_MSIL2A.xml"))
  en_carpeta(tmp, utils::zip(file.path(destino, sub("SAFE$", "zip", safe)), safe, flags = "-r9Xq"))
}

landsat(7, as.Date("2015-03-05"), escena(0.21, 1.03, cx = 0.15, cy = 0.80, r = 0.07))
landsat(8, as.Date("2020-03-10"), escena(0.18, 1.00))
landsat(9, as.Date("2025-03-08"), escena(0.14, 0.92, quemado = TRUE, cx = 0.45, cy = 0.55, r = 0.08))
sentinel(as.Date("2025-03-12"), escena(0.14, 0.92, quemado = TRUE))

# --- Zonas de estudio: un lago y un bosque
circulo <- function(cx, cy, a, b) {
  t <- seq(0, 2 * pi, length.out = 41)
  cbind(x0 + lado * (cx + a * cos(t)), y0 + lado * (cy + b * sin(t)))
}
zonas <- rbind(vect(circulo(0.36, 0.40, 0.30, 0.21), "polygons", crs = crs_ej),
               vect(circulo(0.62, 0.86, 0.24, 0.10), "polygons", crs = crs_ej))
zonas$nombre <- c("lago", "bosque")
writeVector(zonas, file.path(destino, "zonas.gpkg"), overwrite = TRUE)
print(file.info(list.files(destino, full.names = TRUE))["size"])
