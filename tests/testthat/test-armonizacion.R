test_that("Etapa 1: coeficientes de Jensen et al. 2026 tienen precision completa y coinciden con el resumen a 4 decimales", {
  jensen <- coeficientes_armonizacion("jensen2026")

  expect_named(jensen, c("indice", "banda"))
  expect_named(jensen$indice, c("NDVI", "EVI"))
  expect_named(jensen$banda, c("azul", "verde", "rojo", "nir", "swir1"))

  # Tabla 1: polinomios sobre el indice (L7_to_L8)
  expect_equal(
    jensen$indice$NDVI,
    c(
      b0 = 0.0054707061849370575,
      b1 = 1.2289337840639405,
      b2 = -0.3196664815824306,
      b3 = 0.05754890717804528
    ),
    tolerance = 1e-10
  )
  expect_equal(
    jensen$indice$EVI,
    c(
      b0 = 0.017392331910862424,
      b1 = 1.08119520651411,
      b2 = -0.1660103303647702,
      b3 = 0.027096608540091438
    ),
    tolerance = 1e-10
  )

  # Tabla 2: rectas por banda (solo b0 y b1, sin polinomios por banda)
  for (nm in names(jensen$banda)) {
    expect_named(jensen$banda[[nm]], c("b0", "b1"))
  }

  expect_equal(
    jensen$banda$azul,
    c(b0 = 0.0017970652445072899, b1 = 0.8837077885716829),
    tolerance = 1e-10
  )
  expect_equal(
    jensen$banda$verde,
    c(b0 = 0.005391496327775858, b1 = 0.9138923526235012),
    tolerance = 1e-10
  )
  expect_equal(
    jensen$banda$rojo,
    c(b0 = 0.0012672091502530791, b1 = 0.9386995665209721),
    tolerance = 1e-10
  )
  expect_equal(
    jensen$banda$nir,
    c(b0 = 0.026380730396490026, b1 = 0.9407437632945115),
    tolerance = 1e-10
  )
  expect_equal(
    jensen$banda$swir1,
    c(b0 = 0.016745357953014794, b1 = 0.9271375191173314),
    tolerance = 1e-10
  )

  # Redondeo a 4 decimales frente a RESUMEN_Respectrales.md
  expect_equal(
    round(unname(jensen$indice$NDVI), 4),
    c(0.0055, 1.2289, -0.3197, 0.0575),
    tolerance = 1e-10
  )
  expect_equal(
    round(unname(jensen$indice$EVI), 4),
    c(0.0174, 1.0812, -0.1660, 0.0271),
    tolerance = 1e-10
  )
  expect_equal(round(unname(jensen$banda$azul), 4),  c(0.0018, 0.8837), tolerance = 1e-10)
  expect_equal(round(unname(jensen$banda$verde), 4), c(0.0054, 0.9139), tolerance = 1e-10)
  expect_equal(round(unname(jensen$banda$rojo), 4),  c(0.0013, 0.9387), tolerance = 1e-10)
  expect_equal(round(unname(jensen$banda$nir), 4),   c(0.0264, 0.9407), tolerance = 1e-10)
  expect_equal(round(unname(jensen$banda$swir1), 4), c(0.0167, 0.9271), tolerance = 1e-10)
})

test_that("Etapa 1: coeficientes OLS de Roy et al. 2016 coinciden con la tabla 2", {
  roy <- coeficientes_armonizacion("roy2016")

  expect_named(roy, c("indice", "banda"))
  expect_length(roy$indice, 0L)
  expect_named(roy$banda, c("azul", "verde", "rojo", "nir", "swir1"))

  expect_equal(roy$banda$azul,  c(b0 = 0.0003, b1 = 0.8474), tolerance = 1e-10)
  expect_equal(roy$banda$verde, c(b0 = 0.0088, b1 = 0.8483), tolerance = 1e-10)
  expect_equal(roy$banda$rojo,  c(b0 = 0.0061, b1 = 0.9047), tolerance = 1e-10)
  expect_equal(roy$banda$nir,   c(b0 = 0.0412, b1 = 0.8462), tolerance = 1e-10)
  expect_equal(roy$banda$swir1, c(b0 = 0.0254, b1 = 0.8937), tolerance = 1e-10)
})

test_that("Etapa 1: metodo ninguno devuelve tablas vacias y desconocido falla", {
  ninguno <- coeficientes_armonizacion("ninguno")
  expect_equal(ninguno, list(indice = list(), banda = list()))

  expect_error(coeficientes_armonizacion("L8_to_L7"), "No reconozco")
  expect_error(coeficientes_armonizacion(NA_character_), "No reconozco")
})

test_that("Etapa 2: tabla de 9 indices coincide sin armonizar, con Jensen y con Roy", {
  bandas_orig <- list(
    azul  = 0.04,
    verde = 0.07,
    rojo  = 0.06,
    nir   = 0.30,
    swir1 = 0.18
  )

  esperados <- data.frame(
    indice = c("NDVI", "EVI", "GNDVI", "SAVI", "NDMI", "NDWI", "MNDWI", "NDTI", "FAI"),
    sin_armonizar = c(
      0.666666666667,
      0.441176470588,
      0.621621621622,
      0.418604651163,
      0.250000000000,
     -0.621621621622,
     -0.440000000000,
     -0.076923076923,
      0.218787878788
    ),
    jensen2026 = c(
      0.699737431799,
      0.464405279893,
      0.632963669030,
      0.434686029418,
      0.253890944977,
     -0.632963669030,
     -0.451655445111,
     -0.092749005536,
      0.223269817823
    ),
    roy2016 = c(
      0.660242740025,
      0.418804010616,
      0.624596342373,
      0.411503059237,
      0.226029759456,
     -0.624596342373,
     -0.464084858536,
     -0.060662865677,
      0.206967685535
    ),
    stringsAsFactors = FALSE
  )

  cat_idx <- catalogo_indices()
  coef_j <- coeficientes_armonizacion("jensen2026")
  long_etm <- longitudes_landsat("ETM")
  long_oli <- longitudes_landsat("OLI")

  for (i in seq_len(nrow(esperados))) {
    sigla <- esperados$indice[[i]]
    nombres_bandas <- cat_idx[[sigla]]$bandas_landsat
    b_p <- bandas_orig[nombres_bandas]
    recortar <- recortar_bandas_indice(sigla)

    val_orig <- evaluar_formula_candidatos(sigla, b_p, long_etm)$valor
    expect_equal(val_orig, esperados$sin_armonizar[[i]], tolerance = 1e-10, label = paste(sigla, "orig"))
    expect_null(names(val_orig))

    if (sigla %in% c("NDVI", "EVI")) {
      val_jensen <- ajustar_indice(val_orig, coef_j$indice[[sigla]])
    } else {
      b_jensen <- ajustar_bandas(b_p, "jensen2026", recortar = recortar)
      val_jensen <- evaluar_formula_candidatos(sigla, b_jensen, long_oli)$valor
    }
    expect_equal(val_jensen, esperados$jensen2026[[i]], tolerance = 1e-10, label = paste(sigla, "jensen"))
    expect_null(names(val_jensen))

    b_roy <- ajustar_bandas(b_p, "roy2016", recortar = recortar)
    val_roy <- evaluar_formula_candidatos(sigla, b_roy, long_oli)$valor
    expect_equal(val_roy, esperados$roy2016[[i]], tolerance = 1e-10, label = paste(sigla, "roy"))
    expect_null(names(val_roy))
  }
})

test_that("Etapa 2: ajustar_indice respeta 0.5, 0, negativos, NA y no hereda nombres de coeficientes", {
  coef_j <- coeficientes_armonizacion("jensen2026")$indice

  res_ndvi <- ajustar_indice(c(0.5, -0.2, 0, NA_real_), coef_j$NDVI)
  expect_null(names(res_ndvi))
  expect_equal(res_ndvi[1], 0.547214591219, tolerance = 1e-10)
  expect_equal(res_ndvi[2], -0.2, tolerance = 1e-10)
  expect_equal(res_ndvi[3], coef_j$NDVI[["b0"]], tolerance = 1e-10)
  expect_true(is.na(res_ndvi[4]))

  # Escalar suelto tampoco debe heredar el nombre "b0"
  ndvi_cero <- ajustar_indice(0, coef_j$NDVI)
  expect_null(names(ndvi_cero))
  expect_equal(ndvi_cero, coef_j$NDVI[["b0"]], tolerance = 1e-10)

  evi_mitad <- ajustar_indice(0.5, coef_j$EVI)
  expect_null(names(evi_mitad))
  expect_equal(evi_mitad, 0.519874428644, tolerance = 1e-10)
})

test_that("Etapa 2: ajustar_bandas busca por nombre, aplica recorte previo y no hereda nombres b0/b1", {
  # Rojo de -0.01 con Jensen con y sin recorte
  con_recorte <- ajustar_bandas(list(rojo = -0.01), "jensen2026", recortar = TRUE)
  sin_recorte <- ajustar_bandas(list(rojo = -0.01), "jensen2026", recortar = FALSE)

  expect_null(names(con_recorte$rojo))
  expect_null(names(sin_recorte$rojo))
  expect_equal(con_recorte$rojo, 0.0012672091502531, tolerance = 1e-10)
  expect_equal(sin_recorte$rojo, -0.0081197865149566, tolerance = 1e-10)

  # SAVI con nir 0.30 y rojo -0.01 da 0.569232552270 con Jensen
  b_savi <- ajustar_bandas(list(nir = 0.30, rojo = -0.01), "jensen2026", recortar = TRUE)
  val_savi <- evaluar_formula_candidatos("SAVI", b_savi, longitudes_landsat("OLI"))$valor
  expect_equal(val_savi, 0.569232552270, tolerance = 1e-10)

  # Busqueda por nombre de banda, independiente del orden de la lista
  orden_a <- ajustar_bandas(list(rojo = 0.06, nir = 0.30, swir1 = 0.18), "jensen2026", recortar = FALSE)
  orden_b <- ajustar_bandas(list(swir1 = 0.18, rojo = 0.06, nir = 0.30), "jensen2026", recortar = FALSE)
  expect_equal(orden_a$rojo,  orden_b$rojo,  tolerance = 1e-10)
  expect_equal(orden_a$nir,   orden_b$nir,   tolerance = 1e-10)
  expect_equal(orden_a$swir1, orden_b$swir1, tolerance = 1e-10)

  # NA se conserva tanto con recorte como sin recorte
  con_na <- ajustar_bandas(list(nir = c(0.30, NA_real_, -0.05)), "roy2016", recortar = TRUE)
  expect_true(is.na(con_na$nir[2]))
  expect_equal(con_na$nir[3], 0.0412, tolerance = 1e-10)
})

test_that("Etapa 3: plan_armonizacion cubre los 9 casos en orden de prioridad y respeta el orden recibido", {
  todos_l7 <- c("MMRI", "MVI", "NDWI", "MNDWI", "NDTI", "FAI", "GNDVI", "SAVI", "NDMI", "NDVI", "EVI")

  # Caso 1: metodo = "ninguno" gana incluso sobre OLI, TM y ETM
  p_ninguno_oli <- plan_armonizacion("OLI", c("NDVI", "MMRI", "NDWI"), "ninguno", TRUE)
  expect_identical(p_ninguno_oli$indice, c("NDVI", "MMRI", "NDWI"))
  expect_identical(p_ninguno_oli$forma, rep("ninguna", 3L))
  expect_identical(p_ninguno_oli$armonizado, rep(FALSE, 3L))
  expect_identical(p_ninguno_oli$motivo, rep("No se pidi\u00f3 armonizar", 3L))

  p_ninguno_etm <- plan_armonizacion("ETM", todos_l7, "ninguno", TRUE)
  expect_identical(p_ninguno_etm$forma, rep("ninguna", length(todos_l7)))
  expect_identical(p_ninguno_etm$armonizado, rep(FALSE, length(todos_l7)))
  expect_identical(p_ninguno_etm$motivo, rep("No se pidi\u00f3 armonizar", length(todos_l7)))

  # Caso 2: grupo OLI
  p_oli <- plan_armonizacion("OLI", todos_l7, "jensen2026", TRUE)
  expect_identical(p_oli$indice, todos_l7)
  expect_identical(p_oli$forma, rep("ninguna", length(todos_l7)))
  expect_identical(p_oli$armonizado, rep(FALSE, length(todos_l7)))
  expect_identical(p_oli$motivo, rep("Landsat 8 y 9 son la referencia", length(todos_l7)))

  # Caso 3: grupo TM
  p_tm <- plan_armonizacion("TM", todos_l7, "roy2016", TRUE)
  expect_identical(p_tm$indice, todos_l7)
  expect_identical(p_tm$forma, rep("ninguna", length(todos_l7)))
  expect_identical(p_tm$armonizado, rep(FALSE, length(todos_l7)))
  expect_identical(p_tm$motivo, rep("Landsat 4 y 5 no se armonizan", length(todos_l7)))

  # Casos 4, 5, 7 y 8 en ETM con Jensen y armonizar_agua = FALSE (orden arbitrario conservado)
  orden_entrada <- c("FAI", "MVI", "SAVI", "NDVI", "NDWI", "EVI", "GNDVI", "MMRI", "NDMI", "MNDWI", "NDTI")
  p_etm_j_f <- plan_armonizacion("ETM", orden_entrada, "jensen2026", FALSE)
  expect_identical(names(p_etm_j_f), c("indice", "forma", "armonizado", "motivo"))
  expect_identical(p_etm_j_f$indice, orden_entrada)

  expect_identical(
    p_etm_j_f[p_etm_j_f$indice %in% c("MMRI", "MVI"), "forma"],
    c("ninguna", "ninguna")
  )
  expect_identical(
    p_etm_j_f[p_etm_j_f$indice %in% c("MMRI", "MVI"), "armonizado"],
    c(FALSE, FALSE)
  )
  expect_identical(
    p_etm_j_f[p_etm_j_f$indice %in% c("MMRI", "MVI"), "motivo"],
    rep("Los \u00edndices de manglares no se armonizan", 2L)
  )

  expect_identical(
    p_etm_j_f[p_etm_j_f$indice %in% c("FAI", "NDWI", "MNDWI", "NDTI"), "forma"],
    rep("ninguna", 4L)
  )
  expect_identical(
    p_etm_j_f[p_etm_j_f$indice %in% c("FAI", "NDWI", "MNDWI", "NDTI"), "armonizado"],
    rep(FALSE, 4L)
  )
  expect_identical(
    p_etm_j_f[p_etm_j_f$indice %in% c("FAI", "NDWI", "MNDWI", "NDTI"), "motivo"],
    rep("Los \u00edndices de agua no se armonizan", 4L)
  )

  expect_identical(
    p_etm_j_f[p_etm_j_f$indice %in% c("SAVI", "GNDVI", "NDMI"), "forma"],
    rep("banda", 3L)
  )
  expect_identical(
    p_etm_j_f[p_etm_j_f$indice %in% c("SAVI", "GNDVI", "NDMI"), "armonizado"],
    rep(TRUE, 3L)
  )
  expect_identical(
    p_etm_j_f[p_etm_j_f$indice %in% c("SAVI", "GNDVI", "NDMI"), "motivo"],
    rep("Ajustado por banda; sin validaci\u00f3n publicada", 3L)
  )

  expect_identical(
    p_etm_j_f[p_etm_j_f$indice %in% c("NDVI", "EVI"), "forma"],
    c("indice", "indice")
  )
  expect_identical(
    p_etm_j_f[p_etm_j_f$indice %in% c("NDVI", "EVI"), "armonizado"],
    c(TRUE, TRUE)
  )
  expect_identical(
    p_etm_j_f[p_etm_j_f$indice %in% c("NDVI", "EVI"), "motivo"],
    rep("Ajustado sobre el \u00edndice", 2L)
  )

  # Caso 6 y Caso 9: ETM con Roy y armonizar_agua = TRUE
  p_etm_r_t <- plan_armonizacion("ETM", c("NDWI", "MNDWI", "NDTI", "FAI", "NDVI", "EVI", "GNDVI"), "roy2016", TRUE)
  expect_identical(
    p_etm_r_t[1:4, "forma"],
    rep("banda", 4L)
  )
  expect_identical(
    p_etm_r_t[1:4, "armonizado"],
    rep(TRUE, 4L)
  )
  expect_identical(
    p_etm_r_t[1:4, "motivo"],
    rep("Ajuste experimental: puede borrar agua del mapa", 4L)
  )
  expect_identical(p_etm_r_t[5:6, "forma"], c("banda", "banda"))
  expect_identical(p_etm_r_t[5:6, "armonizado"], c(TRUE, TRUE))
  expect_identical(p_etm_r_t[5:6, "motivo"], rep("Ajustado por banda", 2L))
  expect_identical(p_etm_r_t[7, "motivo"], "Ajustado por banda; sin validaci\u00f3n publicada")

  # NDVI siempre cuenta como vegetacion aunque se pida con la familia "agua"
  p_fam_agua <- plan_armonizacion("ETM", "agua", "jensen2026", FALSE)
  expect_identical(p_fam_agua$indice, c("NDVI", "NDWI", "MNDWI", "NDTI", "FAI"))
  expect_identical(p_fam_agua$forma[p_fam_agua$indice == "NDVI"], "indice")
  expect_true(p_fam_agua$armonizado[p_fam_agua$indice == "NDVI"])
  expect_identical(p_fam_agua$motivo[p_fam_agua$indice == "NDVI"], "Ajustado sobre el \u00edndice")
  expect_identical(
    p_fam_agua$motivo[p_fam_agua$indice != "NDVI"],
    rep("Los \u00edndices de agua no se armonizan", 4L)
  )
})

test_that("Etapa 3: plan_armonizacion se detiene con Sentinel-2 o metodo desconocido", {
  expect_error(
    plan_armonizacion("S2", "NDVI", "jensen2026", FALSE),
    "Sentinel-2 no se armoniza"
  )
  expect_error(
    plan_armonizacion("Sentinel-2", "NDVI", "ninguno", FALSE),
    "Sentinel-2 no se armoniza"
  )
  expect_error(
    plan_armonizacion("ETM", "NDVI", "metodo_inexistente", FALSE),
    "No reconozco el m\u00e9todo"
  )
})

# Ayudas locales para las pruebas de la Etapa 4 (sin modificar test-calcular_indices.R ni fixtures)
ruta_esc_armo <- function(...) {
  testthat::test_path("fixtures", "esc", ...)
}

copiar_dir_armo <- function(origen, destino_padre, nombre = basename(origen)) {
  dest <- file.path(destino_padre, nombre)
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  archivos <- list.files(origen, full.names = TRUE)
  file.copy(archivos, dest, recursive = TRUE)
  dest
}

reescribir_tif_armo <- function(ruta, valores, datatype = "INT2U") {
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

configurar_mtl_decimal_armo <- function(dir_landsat) {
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

dn_desde_refl_armo <- function(refl) {
  ifelse(is.na(refl), 0L, as.integer(round((refl + 0.1) * 10000)))
}

calcular_escena_armo <- function(esc, indices_esc, armonizacion = NULL,
                                 max_filas_bloque = 64L, dir_padre = tempdir()) {
  dir_trabajo <- tempfile("armo_io_", tmpdir = dir_padre)
  dir.create(dir_trabajo, recursive = TRUE, showWarnings = FALSE)
  lote_io <- new.env(parent = emptyenv())
  lote_io$archivos <- character(0)
  args <- list(
    nir                    = "B08",
    excluir_aerosol        = FALSE,
    excluir_sin_clasificar = FALSE,
    conservar_sombras      = FALSE,
    carpeta_temporal       = NULL
  )
  if (!is.null(armonizacion)) {
    args$armonizacion <- armonizacion
  }
  suppressMessages(
    calcular_una_escena(
      esc              = esc,
      indices_esc      = indices_esc,
      args             = args,
      cat              = catalogo_indices(),
      max_filas_bloque = as.integer(max_filas_bloque),
      dir_temporal     = dir_trabajo,
      lote_io          = lote_io
    )
  )
}

test_that("Etapa 4.1: sin la opcion de armonizar, calcular_una_escena coincide con calcular_indices en etm, oli, tm y s2", {
  tmp <- tempfile("armo_41_")
  dir.create(tmp, recursive = TRUE)
  on.exit({
    gc(verbose = FALSE)
    unlink(tmp, recursive = TRUE, force = TRUE)
  }, add = TRUE)

  rutas <- list(
    etm = ruta_esc_armo("etm"),
    oli = ruta_esc_armo("oli"),
    tm  = ruta_esc_armo("tm"),
    s2  = ruta_esc_armo("s2_511.SAFE")
  )

  for (nm in names(rutas)) {
    esc <- suppressMessages(leer_escenas(rutas[[nm]]))[[1L]]
    idx_ped <- if (nm == "s2") c("NDVI", "NDRE", "NDWI") else c("NDVI", "GNDVI", "NDWI")
    ref <- suppressMessages(calcular_indices(esc, indices = idx_ped))[[1L]]
    dir_sub <- calcular_escena_armo(esc, idx_ped, armonizacion = NULL, dir_padre = tmp)

    expect_false("armonizacion" %in% names(dir_sub$meta$calculo))
    expect_null(dir_sub$meta$calculo$armonizacion)
    expect_identical(dir_sub$conteo, ref$conteo)
    expect_identical(dir_sub$meta$calculo, ref$meta$calculo)

    for (rk in names(ref$indices)) {
      expect_equal(
        as.matrix(terra::values(dir_sub$indices[[rk]])),
        as.matrix(terra::values(ref$indices[[rk]])),
        tolerance = 1e-6
      )
      expect_identical(
        as.matrix(terra::values(dir_sub$estado[[rk]])),
        as.matrix(terra::values(ref$estado[[rk]]))
      )
      expect_identical(
        as.vector(terra::values(dir_sub$negativa[[rk]])),
        as.vector(terra::values(ref$negativa[[rk]]))
      )
    }
  }
})

test_that("Etapa 4.2 y 4.5: en etm con Jensen, NDVI y GNDVI coinciden con cuentas desde DN y dan igual con bloques de 7 y 64 filas", {
  tmp <- tempfile("armo_42_")
  dir.create(tmp, recursive = TRUE)
  on.exit({
    gc(verbose = FALSE)
    unlink(tmp, recursive = TRUE, force = TRUE)
  }, add = TRUE)

  etm_dir <- copiar_dir_armo(ruta_esc_armo("etm"), tmp, "etm_dn")
  b2_tif <- file.path(etm_dir, "LE07_026047_20180720_SR_B2.TIF")
  b3_tif <- file.path(etm_dir, "LE07_026047_20180720_SR_B3.TIF")
  b4_tif <- file.path(etm_dir, "LE07_026047_20180720_SR_B4.TIF")
  qa_tif <- file.path(etm_dir, "LE07_026047_20180720_QA_PIXEL.TIF")
  rs_tif <- file.path(etm_dir, "LE07_026047_20180720_QA_RADSAT.TIF")

  n_cel <- terra::ncell(terra::rast(b2_tif))
  seq_cel <- seq_len(n_cel) - 1L
  dn_b2 <- as.integer(9500L + (seq_cel %% 120L) * 25L)
  dn_b3 <- as.integer(9000L + (seq_cel %% 110L) * 20L)
  dn_b4 <- as.integer(16000L + (seq_cel %% 130L) * 40L)

  reescribir_tif_armo(b2_tif, dn_b2)
  reescribir_tif_armo(b3_tif, dn_b3)
  reescribir_tif_armo(b4_tif, dn_b4)
  reescribir_tif_armo(qa_tif, 21824L)
  reescribir_tif_armo(rs_tif, 0L)

  # Cuentas directas desde los DN con MULT = 2.75e-05 y ADD = -0.2 del MTL
  r_verde <- dn_b2 * 2.75e-05 - 0.2
  r_rojo  <- dn_b3 * 2.75e-05 - 0.2
  r_nir   <- dn_b4 * 2.75e-05 - 0.2

  ndvi_orig <- (r_nir - r_rojo) / (r_nir + r_rojo)
  ndvi_esp <- 0.0054707061849370575 +
    1.2289337840639405 * ndvi_orig -
    0.3196664815824306 * (ndvi_orig^2) +
    0.05754890717804528 * (ndvi_orig^3)

  verde_j <- 0.005391496327775858 + 0.9138923526235012 * r_verde
  nir_j   <- 0.026380730396490026 + 0.9407437632945115 * r_nir
  gndvi_esp <- (nir_j - verde_j) / (nir_j + verde_j)

  esc <- suppressMessages(leer_escenas(etm_dir))[[1L]]
  sin_armo <- suppressMessages(calcular_indices(esc, indices = c("NDVI", "GNDVI")))[[1L]]

  cfg_j <- list(metodo = "jensen2026", armonizar_agua = FALSE)
  res_64 <- calcular_escena_armo(esc, c("NDVI", "GNDVI"), armonizacion = cfg_j, max_filas_bloque = 64L, dir_padre = tmp)
  res_7  <- calcular_escena_armo(esc, c("NDVI", "GNDVI"), armonizacion = cfg_j, max_filas_bloque = 7L,  dir_padre = tmp)

  vals_64 <- terra::values(res_64$indices$r30)
  vals_7  <- terra::values(res_7$indices$r30)

  expect_equal(as.vector(vals_64[, "NDVI"]),  ndvi_esp,  tolerance = 1e-6)
  expect_equal(as.vector(vals_64[, "GNDVI"]), gndvi_esp, tolerance = 1e-6)

  # Bloques de 7 y 64 filas dan exactamente el mismo resultado
  expect_equal(vals_7, vals_64, tolerance = 1e-6)
  expect_identical(terra::values(res_7$estado$r30), terra::values(res_64$estado$r30))
  expect_identical(terra::values(res_7$negativa$r30), terra::values(res_64$negativa$r30))
  expect_identical(res_7$conteo, res_64$conteo)

  # Estado, negativa y conteo no cambian respecto a sin armonizar
  expect_identical(terra::values(res_64$estado$r30), terra::values(sin_armo$estado$r30))
  expect_identical(terra::values(res_64$negativa$r30), terra::values(sin_armo$negativa$r30))
  expect_identical(res_64$conteo, sin_armo$conteo)

  # Metadatos de armonizacion guardados
  meta_a <- res_64$meta$calculo$armonizacion
  expect_identical(meta_a$metodo, "jensen2026")
  expect_false(meta_a$armonizar_agua)
  expect_identical(meta_a$plan$indice, c("NDVI", "GNDVI"))
  expect_named(meta_a$coeficientes$indice, "NDVI")
  expect_named(meta_a$coeficientes$banda, c("verde", "nir"))
})

test_that("Etapa 4.3 y 4.4: oli, tm y ninguno no cambian; agua cambia solo con armonizar_agua = TRUE; manglares nunca cambian", {
  tmp <- tempfile("armo_43_")
  dir.create(tmp, recursive = TRUE)
  on.exit({
    gc(verbose = FALSE)
    unlink(tmp, recursive = TRUE, force = TRUE)
  }, add = TRUE)

  idx_todos <- c("NDVI", "GNDVI", "SAVI", "EVI", "NDMI", "NDWI", "MNDWI", "NDTI", "FAI", "MMRI", "MVI")

  # OLI y TM no cambian aunque se pida Jensen y armonizar_agua = TRUE
  for (g in c("oli", "tm")) {
    esc_g <- suppressMessages(leer_escenas(ruta_esc_armo(g)))[[1L]]
    ref_g <- suppressMessages(calcular_indices(esc_g, indices = idx_todos))[[1L]]
    arm_g <- calcular_escena_armo(
      esc_g,
      idx_todos,
      armonizacion = list(metodo = "jensen2026", armonizar_agua = TRUE),
      dir_padre = tmp
    )
    expect_equal(terra::values(arm_g$indices$r30), terra::values(ref_g$indices$r30), tolerance = 1e-6)
    expect_identical(terra::values(arm_g$estado$r30), terra::values(ref_g$estado$r30))
    expect_identical(arm_g$conteo, ref_g$conteo)
    expect_false(any(arm_g$meta$calculo$armonizacion$plan$armonizado))
    expect_length(arm_g$meta$calculo$armonizacion$coeficientes$indice, 0L)
    expect_length(arm_g$meta$calculo$armonizacion$coeficientes$banda, 0L)
  }

  # ETM con "ninguno" no cambia nada
  esc_etm <- suppressMessages(leer_escenas(ruta_esc_armo("etm")))[[1L]]
  ref_etm <- suppressMessages(calcular_indices(esc_etm, indices = idx_todos))[[1L]]
  arm_ninguno <- calcular_escena_armo(
    esc_etm,
    idx_todos,
    armonizacion = list(metodo = "ninguno", armonizar_agua = TRUE),
    dir_padre = tmp
  )
  expect_equal(terra::values(arm_ninguno$indices$r30), terra::values(ref_etm$indices$r30), tolerance = 1e-6)
  expect_identical(arm_ninguno$conteo, ref_etm$conteo)

  # ETM con armonizar_agua = FALSE vs TRUE
  arm_agua_no <- calcular_escena_armo(
    esc_etm,
    idx_todos,
    armonizacion = list(metodo = "jensen2026", armonizar_agua = FALSE),
    dir_padre = tmp
  )
  arm_agua_si <- calcular_escena_armo(
    esc_etm,
    idx_todos,
    armonizacion = list(metodo = "jensen2026", armonizar_agua = TRUE),
    dir_padre = tmp
  )

  v_ref <- terra::values(ref_etm$indices$r30)
  v_no  <- terra::values(arm_agua_no$indices$r30)
  v_si  <- terra::values(arm_agua_si$indices$r30)

  for (ag in c("NDWI", "MNDWI", "NDTI", "FAI")) {
    expect_equal(v_no[, ag], v_ref[, ag], tolerance = 1e-6, label = paste(ag, "agua=FALSE"))
    expect_gt(max(abs(v_si[, ag] - v_ref[, ag]), na.rm = TRUE), 1e-4, label = paste(ag, "agua=TRUE"))
  }

  # MMRI y MVI no cambian nunca (ni con Jensen ni con Roy ni con armonizar_agua = TRUE)
  arm_roy_si <- calcular_escena_armo(
    esc_etm,
    c("MMRI", "MVI"),
    armonizacion = list(metodo = "roy2016", armonizar_agua = TRUE),
    dir_padre = tmp
  )
  v_roy_m <- terra::values(arm_roy_si$indices$r30)
  for (mg in c("MMRI", "MVI")) {
    expect_equal(v_no[, mg], v_ref[, mg], tolerance = 1e-6)
    expect_equal(v_si[, mg], v_ref[, mg], tolerance = 1e-6)
    expect_equal(v_roy_m[, mg], v_ref[, mg], tolerance = 1e-6)
  }

  # Sentinel-2 se detiene con detener() si se pasa armonizacion
  esc_s2 <- suppressMessages(leer_escenas(ruta_esc_armo("s2_511.SAFE")))[[1L]]
  expect_error(
    calcular_escena_armo(
      esc_s2,
      "NDVI",
      armonizacion = list(metodo = "jensen2026", armonizar_agua = FALSE),
      dir_padre = tmp
    ),
    "Sentinel-2 no se armoniza"
  )
})

test_that("Etapa 4.6 y 4.7: pixeles con indice negativo, banda negativa, saturacion, nube y EVI fuera de rango con Roy", {
  tmp <- tempfile("armo_46_")
  dir.create(tmp, recursive = TRUE)
  on.exit({
    gc(verbose = FALSE)
    unlink(tmp, recursive = TRUE, force = TRUE)
  }, add = TRUE)

  etm_dir <- copiar_dir_armo(ruta_esc_armo("etm"), tmp, "etm_casos")
  configurar_mtl_decimal_armo(etm_dir)

  b1_tif <- file.path(etm_dir, "LE07_026047_20180720_SR_B1.TIF") # azul
  b2_tif <- file.path(etm_dir, "LE07_026047_20180720_SR_B2.TIF") # verde
  b3_tif <- file.path(etm_dir, "LE07_026047_20180720_SR_B3.TIF") # rojo
  b4_tif <- file.path(etm_dir, "LE07_026047_20180720_SR_B4.TIF") # nir
  b5_tif <- file.path(etm_dir, "LE07_026047_20180720_SR_B5.TIF") # swir1
  qa_tif <- file.path(etm_dir, "LE07_026047_20180720_QA_PIXEL.TIF")
  rs_tif <- file.path(etm_dir, "LE07_026047_20180720_QA_RADSAT.TIF")

  n_cel <- terra::ncell(terra::rast(b1_tif))
  r_azul  <- rep(0.04, n_cel)
  r_verde <- rep(0.07, n_cel)
  r_rojo  <- rep(0.06, n_cel)
  r_nir   <- rep(0.30, n_cel)
  r_swir1 <- rep(0.18, n_cel)
  qa_vals <- rep(21824L, n_cel)
  rs_vals <- rep(0L, n_cel)

  # Pixel 2: indice NDVI negativo (nir = 0.05, rojo = 0.25 -> NDVI = -2/3)
  r_nir[2]  <- 0.05
  r_rojo[2] <- 0.25

  # Pixel 3: una banda negativa (rojo = -0.01, nir = 0.30 -> SAVI Jensen 0.569232552270, estado 2)
  r_rojo[3] <- -0.01
  r_nir[3]  <- 0.30

  # Pixel 4: saturado en banda 3 / rojo (QA_RADSAT bit 2 = 4L -> estado 13 en NDVI/SAVI/EVI, valido en GNDVI)
  rs_vals[4] <- 4L

  # Pixel 5: nube en QA_PIXEL (bit 3 = 8L -> 21832L -> estado 12 y NA en todo)
  qa_vals[5] <- 21832L

  # Pixel 6: EVI con azul = 0.25, nir = 0.10, rojo = 0.05 (-0.263157894737 sin armonizar y con Jensen; codigo 23 con Roy)
  r_azul[6] <- 0.25
  r_nir[6]  <- 0.10
  r_rojo[6] <- 0.05

  reescribir_tif_armo(b1_tif, dn_desde_refl_armo(r_azul))
  reescribir_tif_armo(b2_tif, dn_desde_refl_armo(r_verde))
  reescribir_tif_armo(b3_tif, dn_desde_refl_armo(r_rojo))
  reescribir_tif_armo(b4_tif, dn_desde_refl_armo(r_nir))
  reescribir_tif_armo(b5_tif, dn_desde_refl_armo(r_swir1))
  reescribir_tif_armo(qa_tif, qa_vals)
  reescribir_tif_armo(rs_tif, rs_vals)

  esc <- suppressMessages(leer_escenas(etm_dir))[[1L]]
  idx_sel <- c("NDVI", "GNDVI", "SAVI", "EVI", "FAI")

  ref <- suppressMessages(calcular_indices(esc, indices = idx_sel))[[1L]]
  jen <- calcular_escena_armo(
    esc,
    idx_sel,
    armonizacion = list(metodo = "jensen2026", armonizar_agua = TRUE),
    max_filas_bloque = 7L,
    dir_padre = tmp
  )
  roy <- calcular_escena_armo(
    esc,
    idx_sel,
    armonizacion = list(metodo = "roy2016", armonizar_agua = TRUE),
    max_filas_bloque = 7L,
    dir_padre = tmp
  )

  v_ref <- terra::values(ref$indices$r30)
  v_jen <- terra::values(jen$indices$r30)
  v_roy <- terra::values(roy$indices$r30)
  e_ref <- terra::values(ref$estado$r30)
  e_jen <- terra::values(jen$estado$r30)
  e_roy <- terra::values(roy$estado$r30)
  n_ref <- as.vector(terra::values(ref$negativa$r30))
  n_jen <- as.vector(terra::values(jen$negativa$r30))
  n_roy <- as.vector(terra::values(roy$negativa$r30))

  # REFL_NEGATIVA nunca cambia con armonizacion
  expect_identical(n_jen, n_ref)
  expect_identical(n_roy, n_ref)
  expect_identical(as.integer(n_jen[3]), 4L) # bit de rojo negativo
  expect_true(is.na(n_jen[5]))   # nube queda NA en REFL_NEGATIVA

  # Pixel 1 (normal: 0.04, 0.07, 0.06, 0.30, 0.18) regresa a su mismo pixel con valores de Etapa 2
  expect_equal(unname(v_jen[1, "NDVI"]),  0.699737431799, tolerance = 1e-6)
  expect_equal(unname(v_jen[1, "GNDVI"]), 0.632963669030, tolerance = 1e-6)
  expect_equal(unname(v_jen[1, "SAVI"]),  0.434686029418, tolerance = 1e-6)
  expect_equal(unname(v_jen[1, "EVI"]),   0.464405279893, tolerance = 1e-6)
  expect_equal(unname(v_jen[1, "FAI"]),   0.223269817823, tolerance = 1e-6)
  expect_equal(unname(v_roy[1, "FAI"]),   0.206967685535, tolerance = 1e-6)

  # Pixel 2: NDVI negativo no se modifica con Jensen y conserva estado 1
  expect_equal(unname(v_ref[2, "NDVI"]), -2 / 3, tolerance = 1e-6)
  expect_equal(unname(v_jen[2, "NDVI"]), -2 / 3, tolerance = 1e-6)
  expect_identical(as.integer(e_jen[2, "NDVI"]), 1L)

  # Pixel 3: banda rojo negativa (-0.01) conserva estado 2 en SAVI/NDVI y 3 en EVI/FAI
  expect_equal(unname(v_jen[3, "SAVI"]), 0.569232552270, tolerance = 1e-6)
  expect_identical(as.integer(e_jen[3, "SAVI"]), 2L)
  expect_identical(as.integer(e_roy[3, "SAVI"]), 2L)
  expect_identical(as.integer(e_jen[3, "FAI"]),  3L)
  expect_identical(as.integer(e_roy[3, "EVI"]),  3L)

  # Pixel 4: saturado en rojo -> estado 13 y NA en NDVI/SAVI/EVI/FAI, pero valido en GNDVI
  for (nm_rojo in c("NDVI", "SAVI", "EVI", "FAI")) {
    expect_true(is.na(v_jen[4, nm_rojo]))
    expect_true(is.na(v_roy[4, nm_rojo]))
    expect_identical(as.integer(e_jen[4, nm_rojo]), 13L)
    expect_identical(as.integer(e_roy[4, nm_rojo]), 13L)
  }
  expect_equal(unname(v_jen[4, "GNDVI"]), 0.632963669030, tolerance = 1e-6)
  expect_identical(as.integer(e_jen[4, "GNDVI"]), 1L)

  # Pixel 5: nube -> estado 12 y NA en todos los indices
  expect_true(all(is.na(v_jen[5, ])))
  expect_true(all(is.na(v_roy[5, ])))
  expect_identical(as.integer(e_jen[5, ]), rep(12L, length(idx_sel)))
  expect_identical(as.integer(e_roy[5, ]), rep(12L, length(idx_sel)))

  # Pixel 6 (Punto 7): EVI con azul 0.25, nir 0.10 y rojo 0.05
  expect_equal(unname(v_ref[6, "EVI"]), -0.263157894737, tolerance = 1e-6)
  expect_identical(as.integer(e_ref[6, "EVI"]), 1L)

  # Con Jensen conserva -0.263157894737 y estado 1
  expect_equal(unname(v_jen[6, "EVI"]), -0.263157894737, tolerance = 1e-6)
  expect_identical(as.integer(e_jen[6, "EVI"]), 1L)
  expect_identical(e_jen, e_ref)
  expect_identical(jen$conteo, ref$conteo)

  # Con Roy cae en -1.18 (< -1), queda NA con estado 23 y el conteo refleja el estado final
  expect_true(is.na(v_roy[6, "EVI"]))
  expect_identical(as.integer(e_roy[6, "EVI"]), 23L)
  cnt_ref_evi <- ref$conteo[ref$conteo$indice == "EVI", ]
  cnt_roy_evi <- roy$conteo[roy$conteo$indice == "EVI", ]
  expect_identical(
    cnt_roy_evi$pixeles[cnt_roy_evi$codigo == 23L],
    cnt_ref_evi$pixeles[cnt_ref_evi$codigo == 23L] + 1L
  )
  expect_identical(
    cnt_roy_evi$pixeles[cnt_roy_evi$codigo == 1L],
    cnt_ref_evi$pixeles[cnt_ref_evi$codigo == 1L] - 1L
  )
})
