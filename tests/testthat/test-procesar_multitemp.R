ruta_esc_mt <- function(...) testthat::test_path("fixtures", "esc", ...)

carpeta_con_mt <- function(..., entorno = parent.frame()) {
  d <- tempfile("im\u00e1genes_mt ")
  dir.create(d)
  do.call(on.exit, list(bquote(unlink(.(d), recursive = TRUE, force = TRUE)), add = TRUE), envir = entorno)
  for (f in c(...)) file.copy(ruta_esc_mt(f), d, recursive = TRUE)
  normalizePath(d, winslash = "/")
}

test_that("Etapa 1: detener_si_mezcla_sensores sugiere procesar_multitemp solo cuando hay dos o mas grupos Landsat", {
  im_landsat <- carpeta_con_mt("oli", "etm")
  err_landsat <- tryCatch(
    suppressWarnings(suppressMessages(procesar_escenas(im_landsat))),
    error = function(e) conditionMessage(e)
  )
  expect_match(
    err_landsat,
    "Para comparar varias fechas de Landsat con Landsat 7 ajustado, usa procesar_multitemp\\(\\)\\.$"
  )

  im_s2 <- carpeta_con_mt("oli", "s2_511.SAFE")
  err_s2 <- tryCatch(
    suppressWarnings(suppressMessages(procesar_escenas(im_s2))),
    error = function(e) conditionMessage(e)
  )
  expect_match(err_s2, "Procesa cada grupo por separado:")
  expect_false(grepl("procesar_multitemp", err_s2, fixed = TRUE))
})

test_that("Etapa 1: procesar_tabla respeta el argumento raiz y guarda en RES_MULTITEMP", {
  im <- carpeta_con_mt("oli", "etm")
  plan <- validar_argumentos_procesar("NDVI", NULL, 1, NULL, FALSE, list())
  plan$zona <- resolver_poligono_entrada(NULL)
  entrada <- suppressMessages(resolver_entrada_escenas(
    im,
    cache_tar = plan$cache$tar, cache_zip = plan$cache$zip, cache_mtl = plan$cache$mtl
  ))
  tabla <- preparar_tabla_lote(entrada$tabla)

  res <- suppressWarnings(suppressMessages(
    procesar_tabla(tabla, plan, im, carpeta_salida = NULL, sobrescribir = FALSE, raiz = "RES_MULTITEMP")
  ))

  expect_identical(res$estado$estado, c("lista", "lista"))
  expect_true(dir.exists(file.path(im, "RES_MULTITEMP")))
  expect_false(dir.exists(file.path(im, "RES_INDICES")))
  expect_false(dir.exists(file.path(im, "RES_COMPOSICIONES")))
  expect_length(list.files(file.path(im, "RES_MULTITEMP"), pattern = "^lote_.*_resumen\\.csv$"), 1L)
  expect_length(list.files(file.path(im, "RES_MULTITEMP"), pattern = "^lote_.*_estado\\.csv$"), 1L)
})

ejecutar_lote_interno_mt <- function(im, indices = c("NDVI", "SAVI", "NDWI", "FAI", "MVI"),
                                     armonizacion = list(metodo = "jensen2026", armonizar_agua = FALSE),
                                     sobrescribir = FALSE) {
  plan <- validar_argumentos_procesar(indices, NULL, 1, NULL, sobrescribir, list())
  plan$zona <- resolver_poligono_entrada(NULL)
  if (!is.null(armonizacion)) {
    plan$calculo$armonizacion <- armonizacion
  }
  entrada <- suppressMessages(resolver_entrada_escenas(
    im,
    cache_tar = plan$cache$tar, cache_zip = plan$cache$zip, cache_mtl = plan$cache$mtl
  ))
  tabla <- preparar_tabla_lote(entrada$tabla)
  suppressWarnings(suppressMessages(
    procesar_tabla(tabla, plan, im, carpeta_salida = NULL, sobrescribir = sobrescribir, raiz = "RES_MULTITEMP")
  ))
}

test_that("Etapa 2: columnas de armonizacion, textos de coeficientes, longitudes FAI, .aux.xml y citas", {
  im <- carpeta_con_mt("etm", "tm", "oli")
  res <- ejecutar_lote_interno_mt(
    im,
    indices = c("NDVI", "SAVI", "NDWI", "FAI", "MVI"),
    armonizacion = list(metodo = "jensen2026", armonizar_agua = FALSE)
  )
  tab <- res$resumen

  cols_nuevas <- c("metodo_armonizacion", "armonizado", "coeficientes_armonizacion", "nota_armonizacion")
  expect_identical(utils::tail(names(tab), 4L), cols_nuevas)
  expect_identical(unique(tab$metodo_armonizacion), "jensen2026")

  # ETM (L7): NDVI por indice, SAVI por banda, NDWI/FAI/MVI sin ajustar
  sub_etm <- tab[tab$mision == "L7", ]
  expect_identical(
    sub_etm$armonizado[match(c("NDVI", "SAVI", "NDWI", "FAI", "MVI"), sub_etm$indice)],
    c(TRUE, TRUE, FALSE, FALSE, FALSE)
  )
  expect_identical(
    sub_etm$coeficientes_armonizacion[sub_etm$indice == "NDVI"],
    "b0=0.00547070618493706; b1=1.22893378406394; b2=-0.319666481582431; b3=0.0575489071780453"
  )
  expect_identical(
    sub_etm$coeficientes_armonizacion[sub_etm$indice == "SAVI"],
    "nir: b0=0.02638073039649 b1=0.940743763294511; rojo: b0=0.00126720915025308 b1=0.938699566520972"
  )
  expect_true(all(is.na(sub_etm$coeficientes_armonizacion[sub_etm$indice %in% c("NDWI", "FAI", "MVI")])))
  expect_identical(
    sub_etm$nota_armonizacion[match(c("NDVI", "SAVI", "NDWI", "MVI"), sub_etm$indice)],
    c(
      "Ajustado sobre el \u00edndice",
      "Ajustado por banda; sin validaci\u00f3n publicada",
      "Los \u00edndices de agua no se armonizan",
      "Los \u00edndices de manglares no se armonizan"
    )
  )
  # FAI sin ajustar en ETM conserva las longitudes de ETM
  expect_identical(
    sub_etm$longitudes_fai_nm[sub_etm$indice == "FAI"],
    "rojo=660; nir=835; swir1=1650"
  )

  # TM (L5) y OLI (L8): todo armonizado = FALSE y coeficientes = NA
  sub_tm <- tab[tab$mision == "L5", ]
  expect_true(all(!sub_tm$armonizado))
  expect_true(all(is.na(sub_tm$coeficientes_armonizacion)))
  expect_identical(unique(sub_tm$nota_armonizacion), "Landsat 4 y 5 no se armonizan")

  sub_oli <- tab[tab$mision == "L8", ]
  expect_true(all(!sub_oli$armonizado))
  expect_true(all(is.na(sub_oli$coeficientes_armonizacion)))
  expect_identical(unique(sub_oli$nota_armonizacion), "Landsat 8 y 9 son la referencia")

  # .aux.xml de las capas de indice en ETM
  carp_etm <- res$estado$carpeta[res$estado$mision == "L7"]
  xml_ndwi <- paste(readLines(
    list.files(carp_etm, pattern = "_NDWI_30m\\.tif\\.aux\\.xml$", full.names = TRUE),
    encoding = "UTF-8", warn = FALSE
  ), collapse = "\n")
  expect_match(
    xml_ndwi,
    "<MDI key=\"ARMONIZACION\">jensen2026. Los \u00edndices de agua no se armonizan.</MDI>",
    fixed = TRUE
  )

  xml_ndvi <- paste(readLines(
    list.files(carp_etm, pattern = "_NDVI_30m\\.tif\\.aux\\.xml$", full.names = TRUE),
    encoding = "UTF-8", warn = FALSE
  ), collapse = "\n")
  expect_match(
    xml_ndvi,
    paste0(
      "<MDI key=\"ARMONIZACION\">jensen2026. Ajustado sobre el \u00edndice. ",
      "b0=0.00547070618493706; b1=1.22893378406394; b2=-0.319666481582431; b3=0.0575489071780453</MDI>"
    ),
    fixed = TRUE
  )

  # En capa REFL_NEGATIVA no se agrega ARMONIZACION
  xml_neg <- paste(readLines(
    list.files(carp_etm, pattern = "_REFL_NEGATIVA_30m\\.tif\\.aux\\.xml$", full.names = TRUE),
    encoding = "UTF-8", warn = FALSE
  ), collapse = "\n")
  expect_false(grepl("ARMONIZACION", xml_neg, fixed = TRUE))

  # CITA.txt con Jensen en ETM y ausencia de inciso g) en OLI
  cita_etm_txt <- paste(readLines(
    list.files(carp_etm, pattern = "_CITA\\.txt$", full.names = TRUE),
    encoding = "UTF-8", warn = FALSE
  ), collapse = "\n")
  expect_match(
    cita_etm_txt,
    paste0(
      "g) Ajuste de Landsat 7 hacia Landsat 8 y 9:\n   ",
      "Jensen, E. R., Brooks, A. C., Albano, C. M., McGwire, K. C., Morton, C., ",
      "Arab, S., Crawford, C. J., & Huntington, J. L. (2026). Cross-sensor differences ",
      "in Landsat Collection 2 spectral vegetation indices alter environmental inference. ",
      "Environmental Research Letters, 21, 234033. https://doi.org/10.1088/1748-9326/aec6b3. ",
      "Coeficientes: https://landsat-harmonization.earth (CC BY 4.0)"
    ),
    fixed = TRUE
  )

  carp_oli <- res$estado$carpeta[res$estado$mision == "L8"]
  cita_oli_txt <- paste(readLines(
    list.files(carp_oli, pattern = "_CITA\\.txt$", full.names = TRUE),
    encoding = "UTF-8", warn = FALSE
  ), collapse = "\n")
  expect_false(grepl("g) Ajuste de Landsat 7", cita_oli_txt, fixed = TRUE))
})

test_that("Etapa 2: FAI ajustado usa longitudes OLI, citar_datos con Roy y sin ajuste, y resultados() sin cambios", {
  im_etm <- carpeta_con_mt("etm")
  res_agua <- ejecutar_lote_interno_mt(
    im_etm,
    indices = c("NDVI", "FAI"),
    armonizacion = list(metodo = "roy2016", armonizar_agua = TRUE)
  )
  tab_agua <- res_agua$resumen
  expect_identical(
    tab_agua$longitudes_fai_nm[tab_agua$indice == "FAI"],
    "rojo=655; nir=865; swir1=1609"
  )

  # Cita directa con citar_datos() en objeto indices_escena con Roy y en OLI sin ajuste
  esc_etm <- suppressMessages(leer_escenas(ruta_esc_mt("etm")))[[1L]]
  esc_oli <- suppressMessages(leer_escenas(ruta_esc_mt("oli")))[[1L]]
  dir_tmp <- tempfile("cita_armo_")
  dir.create(dir_tmp, recursive = TRUE)
  on.exit({
    gc(verbose = FALSE)
    unlink(dir_tmp, recursive = TRUE, force = TRUE)
  }, add = TRUE)

  calc_roy <- suppressMessages(calcular_una_escena(
    esc              = esc_etm,
    indices_esc      = "NDVI",
    args             = list(
      nir = "B08", excluir_aerosol = FALSE, excluir_sin_clasificar = FALSE,
      conservar_sombras = FALSE, carpeta_temporal = NULL,
      armonizacion = list(metodo = "roy2016", armonizar_agua = FALSE)
    ),
    cat              = catalogo_indices(),
    max_filas_bloque = 64L,
    dir_temporal     = dir_tmp,
    lote_io          = new.env(parent = emptyenv())
  ))
  c_roy <- citar_datos(calc_roy)
  expect_true("armonizacion" %in% names(c_roy))
  expect_identical(
    c_roy$armonizacion,
    paste0(
      "Roy, D. P., Kovalskyy, V., Zhang, H. K., Vermote, E. F., Yan, L., Kumar, S. S., ",
      "& Egorov, A. (2016). Characterization of Landsat-7 to Landsat-8 reflective ",
      "wavelength and normalized difference vegetation index continuity. Remote Sensing ",
      "of Environment, 185, 57\u201370. https://doi.org/10.1016/j.rse.2015.12.024"
    )
  )
  expect_match(paste(c_roy$texto, collapse = "\n"), "g) Ajuste de Landsat 7 hacia Landsat 8 y 9:", fixed = TRUE)

  dir_tmp2 <- tempfile("cita_oli_", tmpdir = dir_tmp)
  dir.create(dir_tmp2, recursive = TRUE)
  calc_oli <- suppressMessages(calcular_una_escena(
    esc              = esc_oli,
    indices_esc      = "NDVI",
    args             = list(
      nir = "B08", excluir_aerosol = FALSE, excluir_sin_clasificar = FALSE,
      conservar_sombras = FALSE, carpeta_temporal = NULL,
      armonizacion = list(metodo = "jensen2026", armonizar_agua = FALSE)
    ),
    cat              = catalogo_indices(),
    max_filas_bloque = 64L,
    dir_temporal     = dir_tmp2,
    lote_io          = new.env(parent = emptyenv())
  ))
  c_oli <- citar_datos(calc_oli)
  expect_false("armonizacion" %in% names(c_oli))

  # Sin armonizacion, resultados() conserva exactamente las columnas de siempre y sin ARMONIZACION en .aux.xml
  im_sin <- carpeta_con_mt("etm")
  ind_sin <- suppressMessages(calcular_indices(suppressMessages(leer_escenas(file.path(im_sin, "etm"))), "NDVI"))
  tab_sin <- suppressMessages(resultados(ind_sin, carpeta_salida = file.path(im_sin, "salida_sin")))
  expect_false(any(c(
    "metodo_armonizacion", "armonizado", "coeficientes_armonizacion", "nota_armonizacion"
  ) %in% names(tab_sin)))
  xml_sin <- paste(readLines(
    list.files(file.path(im_sin, "salida_sin"), pattern = "_NDVI_30m\\.tif\\.aux\\.xml$", recursive = TRUE, full.names = TRUE),
    encoding = "UTF-8", warn = FALSE
  ), collapse = "\n")
  expect_false(grepl("ARMONIZACION", xml_sin, fixed = TRUE))
})

test_that("Etapa 2: leer_resumen conserva tipos y diferencias_con_lo_pedido detecta metodo y armonizar_agua", {
  im <- carpeta_con_mt("etm", "oli")
  res1 <- ejecutar_lote_interno_mt(
    im,
    indices = c("NDVI", "NDWI"),
    armonizacion = list(metodo = "jensen2026", armonizar_agua = FALSE)
  )
  expect_identical(res1$estado$estado, c("lista", "lista"))

  # En OLI todo armonizado es FALSE y todo coeficientes es NA: al releer conserva logico y texto
  csv_oli <- list.files(res1$estado$carpeta[res1$estado$mision == "L8"], pattern = "_resumen\\.csv$", full.names = TRUE)
  leida_oli <- leer_resumen(csv_oli)
  expect_type(leida_oli$armonizado, "logical")
  expect_type(leida_oli$coeficientes_armonizacion, "character")
  expect_type(leida_oli$metodo_armonizacion, "character")
  expect_type(leida_oli$nota_armonizacion, "character")

  # Repetir igual da "ya estaba" y tabla identica
  res_rep <- ejecutar_lote_interno_mt(
    im,
    indices = c("NDVI", "NDWI"),
    armonizacion = list(metodo = "jensen2026", armonizar_agua = FALSE)
  )
  expect_identical(res_rep$estado$estado, c("ya estaba", "ya estaba"))
  expect_identical(
    vapply(res_rep$resumen, typeof, character(1)),
    vapply(res1$resumen, typeof, character(1))
  )
  expect_equal(res_rep$resumen, res1$resumen)

  # Cambiar metodo falla en todas (incluida OLI) mencionando 'metodo'
  err_met <- tryCatch(
    ejecutar_lote_interno_mt(
      im,
      indices = c("NDVI", "NDWI"),
      armonizacion = list(metodo = "roy2016", armonizar_agua = FALSE)
    ),
    error = function(e) conditionMessage(e)
  )
  expect_match(err_met, "otro valor de metodo", fixed = TRUE)

  # Cambiar armonizar_agua falla solo en L7 (ETM) con 'armonizar_agua'; OLI queda en 'ya estaba'
  res_agua <- ejecutar_lote_interno_mt(
    im,
    indices = c("NDVI", "NDWI"),
    armonizacion = list(metodo = "jensen2026", armonizar_agua = TRUE)
  )
  expect_identical(res_agua$estado$estado[res_agua$estado$mision == "L8"], "ya estaba")
  expect_identical(res_agua$estado$estado[res_agua$estado$mision == "L7"], "error")
  expect_match(res_agua$estado$detalle[res_agua$estado$mision == "L7"], "otro valor de armonizar_agua", fixed = TRUE)
})

# Ayudas para las pruebas de la Etapa 3
multitemp_silencioso <- function(...) {
  suppressWarnings(suppressMessages(procesar_multitemp(...)))
}

reescribir_tif_mt <- function(ruta, valores, datatype = "INT2U") {
  r <- terra::rast(ruta) * 1
  if (length(valores) == 1L) {
    terra::values(r) <- rep(valores, terra::ncell(r))
  } else {
    actuales <- as.vector(terra::values(r))
    actuales[seq_along(valores)] <- valores
    terra::values(r) <- actuales
  }
  f_tmp <- paste0(ruta, ".tmp.tif")
  terra::writeRaster(
    r, f_tmp, overwrite = TRUE,
    wopt = list(datatype = datatype, gdal = "COMPRESS=DEFLATE", progress = 0)
  )
  unlink(ruta)
  file.rename(f_tmp, ruta)
  invisible(ruta)
}

copiar_escena_landsat_mt <- function(origen_nombre, carpeta_padre, subcarpeta,
                                     fecha_vieja = NULL, fecha_nueva = NULL,
                                     zona_vieja = "026047", zona_nueva = "026047") {
  dest <- file.path(carpeta_padre, subcarpeta)
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  for (f in list.files(ruta_esc_mt(origen_nombre), full.names = TRUE)) {
    nm <- basename(f)
    if (!is.null(fecha_vieja) && !is.null(fecha_nueva)) {
      nm <- gsub(fecha_vieja, fecha_nueva, nm, fixed = TRUE)
    }
    if (zona_nueva != zona_vieja) {
      nm <- gsub(zona_vieja, zona_nueva, nm, fixed = TRUE)
    }
    ruta_dest <- file.path(dest, nm)
    if (grepl("_MTL\\.txt$", f)) {
      txt <- readLines(f, warn = FALSE, encoding = "UTF-8")
      if (!is.null(fecha_vieja) && !is.null(fecha_nueva)) {
        g_vieja <- paste(substring(fecha_vieja, c(1, 5, 7), c(4, 6, 8)), collapse = "-")
        g_nueva <- paste(substring(fecha_nueva, c(1, 5, 7), c(4, 6, 8)), collapse = "-")
        txt <- gsub(g_vieja, g_nueva, gsub(fecha_vieja, fecha_nueva, txt, fixed = TRUE), fixed = TRUE)
      }
      if (zona_nueva != zona_vieja) {
        path_num <- as.integer(substr(zona_nueva, 1L, 3L))
        row_num <- as.integer(substr(zona_nueva, 4L, 6L))
        txt <- gsub(zona_vieja, zona_nueva, txt, fixed = TRUE)
        txt <- sub("WRS_PATH\\s*=\\s*[0-9]+", paste0("WRS_PATH = ", path_num), txt)
        txt <- sub("WRS_ROW\\s*=\\s*[0-9]+", paste0("WRS_ROW = ", row_num), txt)
      }
      writeLines(txt, ruta_dest, useBytes = TRUE)
    } else {
      file.copy(f, ruta_dest)
    }
  }
  dest
}

archivos_de_mt <- function(carpeta) {
  f <- list.files(carpeta, recursive = TRUE, full.names = TRUE)
  f <- f[!grepl("/lote_[^/]*$", f)]
  stats::setNames(unname(tools::md5sum(f)), substring(f, nchar(carpeta) + 2L))
}

zona_de_prueba_mt <- function(encoger = 5, id = "zona 1") {
  r_ref <- terra::rast(list.files(ruta_esc_mt("oli"), "SR_B4", full.names = TRUE))
  e <- as.vector(terra::ext(r_ref))
  m <- encoger * 30
  p <- terra::vect(
    sprintf(
      "POLYGON ((%1$f %3$f, %2$f %3$f, %2$f %4$f, %1$f %4$f, %1$f %3$f))",
      e[1] + m, e[2] - m, e[3] + m, e[4] - m
    ),
    crs = terra::crs(r_ref)
  )
  p$id_unidad <- id
  p
}

test_that("Etapa 3 (1, 2, 3): mapas de etm (NDVI y NDWI), oli y tm frente a procesar_escenas()", {
  # 1. etm, NDVI con pixeles >= 0, < 0 y NA (sin usar ajustar_indice en la prueba)
  im_etm <- carpeta_con_mt("etm")
  b3_tif <- file.path(im_etm, "etm", "LE07_026047_20180720_SR_B3.TIF")
  b4_tif <- file.path(im_etm, "etm", "LE07_026047_20180720_SR_B4.TIF")
  n_cel <- terra::ncell(terra::rast(b3_tif))
  dn3 <- as.integer(9000L + ((seq_len(n_cel) - 1L) %% 80L) * 20L)
  dn4 <- as.integer(15000L + ((seq_len(n_cel) - 1L) %% 90L) * 35L)
  # Pixeles con NDVI < 0 (rojo > nir) y sin dato (DN = 0)
  dn3[2:5] <- 18000L
  dn4[2:5] <- 9500L
  dn3[6:7] <- 0L
  reescribir_tif_mt(b3_tif, dn3)
  reescribir_tif_mt(b4_tif, dn4)

  res_pe <- suppressWarnings(suppressMessages(
    procesar_escenas(im_etm, indices = c("NDVI", "NDWI"), combinacion = NULL)
  ))
  res_mt <- multitemp_silencioso(im_etm, indices = c("NDVI", "NDWI"))

  x <- as.vector(terra::values(terra::rast(res_pe$resumen$archivo[res_pe$resumen$indice == "NDVI"])))
  y <- as.vector(terra::values(terra::rast(res_mt$resumen$archivo[res_mt$resumen$indice == "NDVI"])))

  expect_identical(is.na(y), is.na(x))
  pos_ge0 <- !is.na(x) & (x >= 0)
  pos_lt0 <- !is.na(x) & (x < 0)
  expect_true(any(pos_ge0) && any(pos_lt0) && any(is.na(x)))

  esperado_ge0 <- 0.0054707061849370575 +
    1.2289337840639405 * x[pos_ge0] -
    0.3196664815824306 * x[pos_ge0]^2 +
    0.05754890717804528 * x[pos_ge0]^3
  expect_equal(y[pos_ge0], esperado_ge0, tolerance = 1e-6)
  expect_equal(y[pos_lt0], x[pos_lt0], tolerance = 1e-6)

  # 2. etm, NDWI: igual por defecto y distinto con "experimental"
  ndwi_pe <- as.vector(terra::values(terra::rast(res_pe$resumen$archivo[res_pe$resumen$indice == "NDWI"])))
  ndwi_mt_def <- as.vector(terra::values(terra::rast(res_mt$resumen$archivo[res_mt$resumen$indice == "NDWI"])))
  expect_equal(ndwi_mt_def, ndwi_pe, tolerance = 1e-6)

  res_mt_exp <- multitemp_silencioso(
    im_etm,
    indices = "NDWI",
    armonizar_agua = "experimental",
    carpeta_salida = file.path(im_etm, "exp_out")
  )
  ndwi_mt_exp <- as.vector(terra::values(terra::rast(res_mt_exp$resumen$archivo[res_mt_exp$resumen$indice == "NDWI"])))
  expect_gt(max(abs(ndwi_mt_exp - ndwi_pe), na.rm = TRUE), 1e-3)

  # 3. oli y tm: todos los mapas iguales a los de procesar_escenas()
  for (g in c("oli", "tm")) {
    im_g <- carpeta_con_mt(g)
    pe_g <- suppressWarnings(suppressMessages(
      procesar_escenas(im_g, indices = c("todos", "MMRI", "MVI"), combinacion = NULL)
    ))
    mt_g <- multitemp_silencioso(im_g, indices = c("todos", "MMRI", "MVI"))
    expect_identical(mt_g$resumen$indice, pe_g$resumen$indice)
    for (k in seq_len(nrow(pe_g$resumen))) {
      v_pe <- as.vector(terra::values(terra::rast(pe_g$resumen$archivo[k])))
      v_mt <- as.vector(terra::values(terra::rast(mt_g$resumen$archivo[k])))
      expect_equal(v_mt, v_pe, tolerance = 1e-6)
    }
  }
})

test_that("Etapa 3 (4, 5, 6, 7): lote mixto en RES_MULTITEMP, convivencia con procesar_escenas, reanudacion y escena danada", {
  # 4. oli, tm y etm juntos
  im <- carpeta_con_mt("oli", "tm", "etm")
  res <- multitemp_silencioso(im, indices = c("NDVI", "NDWI"))
  expect_identical(res$estado$estado, c("lista", "lista", "lista"))
  expect_setequal(format(unique(res$resumen$fecha), "%Y-%m-%d"), c("2010-06-15", "2018-07-20", "2023-08-25"))
  expect_true(dir.exists(file.path(im, "RES_MULTITEMP")))
  expect_false(dir.exists(file.path(im, "RES_INDICES")))
  expect_false(dir.exists(file.path(im, "RES_COMPOSICIONES")))
  expect_length(list.files(file.path(im, "RES_MULTITEMP"), pattern = "^lote_.*_resumen\\.csv$"), 1L)

  # 6. Repetir da "ya estaba" y misma tabla; con roy2016 no cambia nada y dice metodo; con experimental falla solo L7 y dice armonizar_agua
  antes <- archivos_de_mt(file.path(im, "RES_MULTITEMP"))
  rep1 <- multitemp_silencioso(im, indices = c("NDVI", "NDWI"))
  expect_identical(rep1$estado$estado, c("ya estaba", "ya estaba", "ya estaba"))
  expect_equal(rep1$resumen, res$resumen)

  err_roy <- tryCatch(
    multitemp_silencioso(im, indices = c("NDVI", "NDWI"), metodo = "roy2016"),
    error = function(e) conditionMessage(e)
  )
  expect_match(err_roy, "metodo", fixed = TRUE)
  expect_identical(archivos_de_mt(file.path(im, "RES_MULTITEMP")), antes)

  rep_exp <- multitemp_silencioso(im, indices = c("NDVI", "NDWI"), armonizar_agua = "experimental")
  expect_identical(rep_exp$estado$estado[rep_exp$estado$mision == "L7"], "error")
  expect_identical(rep_exp$estado$estado[rep_exp$estado$mision != "L7"], c("ya estaba", "ya estaba"))
  expect_match(rep_exp$estado$detalle[rep_exp$estado$mision == "L7"], "armonizar_agua", fixed = TRUE)

  # 5. Con la misma carpeta_salida, procesar_escenas() y procesar_multitemp() no se pisan
  im_una <- carpeta_con_mt("etm")
  compartida <- file.path(im_una, "SALIDA_COMUN")
  r_pe <- suppressWarnings(suppressMessages(
    procesar_escenas(im_una, indices = "NDVI", carpeta_salida = compartida)
  ))
  huella_ind <- archivos_de_mt(file.path(compartida, "RES_INDICES"))
  huella_col <- archivos_de_mt(file.path(compartida, "RES_COMPOSICIONES"))
  r_mt <- multitemp_silencioso(im_una, indices = "NDVI", carpeta_salida = compartida)
  expect_true(dir.exists(file.path(compartida, "RES_MULTITEMP")))
  expect_identical(archivos_de_mt(file.path(compartida, "RES_INDICES")), huella_ind)
  expect_identical(archivos_de_mt(file.path(compartida, "RES_COMPOSICIONES")), huella_col)
  v_pe_c <- as.vector(terra::values(terra::rast(r_pe$resumen$archivo[1L])))
  v_mt_c <- as.vector(terra::values(terra::rast(r_mt$resumen$archivo[1L])))
  expect_gt(max(abs(v_mt_c - v_pe_c), na.rm = TRUE), 1e-3)

  # 7. Imagen danada (sin SR_B4) queda en "error" y las demas en "lista"
  im_danada <- carpeta_con_mt("oli", "tm", "etm")
  unlink(list.files(file.path(im_danada, "etm"), pattern = "SR_B4\\.TIF$", full.names = TRUE))
  r_dan <- multitemp_silencioso(im_danada, indices = "NDVI")
  expect_identical(r_dan$estado$estado[r_dan$estado$mision == "L7"], "error")
  expect_identical(r_dan$estado$estado[r_dan$estado$mision != "L7"], c("lista", "lista"))
})

test_that("Etapa 3 (8, 9): filtro de meses (aceptados, rechazados, vacio) y rechazo/exclusion de Sentinel-2", {
  im <- carpeta_con_mt("tm", "etm", "oli") # junio (6), julio (7), agosto (8)
  copiar_escena_landsat_mt("oli", im, "oli_sep", fecha_vieja = "20230825", fecha_nueva = "20230915")

  # Formas aceptadas: numeros, nombres con mayusculas/espacios, "setiembre", numero en texto y repetidos
  msgs_1 <- testthat::capture_messages(
    r_m1 <- suppressWarnings(procesar_multitemp(
      im, indices = "NDVI",
      meses = c("  SETIEMBRE ", "8", 7, "julio", "08"),
      carpeta_salida = file.path(im, "out_m1")
    ))
  )
  expect_identical(nrow(r_m1$estado), 3L)
  expect_true(any(grepl(
    "^De 4 im\u00e1genes, 3 son de julio, agosto y septiembre\\.$",
    trimws(msgs_1)
  )))

  # Singular cuando queda 1 de varias y cuando habia 1 sola
  msgs_una_de_varias <- testthat::capture_messages(
    r_m2 <- suppressWarnings(procesar_multitemp(
      im, indices = "NDVI", meses = c("febrero", "junio"),
      carpeta_salida = file.path(im, "out_m2")
    ))
  )
  expect_identical(nrow(r_m2$estado), 1L)
  expect_true(any(grepl(
    "^De 4 im\u00e1genes, 1 es de los meses que pediste\\.$",
    trimws(msgs_una_de_varias)
  )))

  im_sola <- carpeta_con_mt("etm")
  msgs_sola <- testthat::capture_messages(
    suppressWarnings(procesar_multitemp(im_sola, indices = "NDVI", meses = 7))
  )
  expect_true(any(grepl(
    "^De 1 imagen, 1 es de los meses que pediste\\.$",
    trimws(msgs_sola)
  )))

  # Mes sin imagenes
  im3 <- carpeta_con_mt("tm", "etm", "oli")
  expect_error(
    procesar_multitemp(im3, indices = "NDVI", meses = "enero"),
    "^No hay im\u00e1genes de enero\\. Las que hay son de junio, julio y agosto\\.$"
  )

  # Formas rechazadas de meses
  msg_mal_mes <- paste0(
    "^No entend\u00ed el valor de 'meses'\\. ",
    "Usa n\u00fameros del 1 al 12 o nombres completos, por ejemplo: meses = c\\(\"febrero\", \"marzo\"\\)\\.$"
  )
  for (invalido in list(0, 13, 1.5, "feb", NA, TRUE, character(0), "0", "13", "1.5")) {
    expect_error(procesar_multitemp(im3, meses = invalido), msg_mal_mes)
  }

  # 9. Sentinel-2: se detiene con oli + s2_511.SAFE (abril); sigue si meses o lotes la dejan fuera
  im_s2 <- carpeta_con_mt("oli", "s2_511.SAFE")
  tabla_s2 <- suppressMessages(buscar_escenas(im_s2))
  n_oli <- tabla_s2$n[tabla_s2$grupo == "OLI"]
  expect_error(
    procesar_multitemp(im_s2, indices = "NDVI"),
    paste0(
      "^Hay im\u00e1genes de Sentinel-2 y procesar_multitemp\\(\\) es solo para Landsat: ",
      "el ajuste entre sat\u00e9lites no existe para Sentinel-2\\. No se proces\u00f3 ninguna\\. ",
      "Para usar solo las de Landsat: lotes = ", n_oli, "$"
    )
  )

  im_solo_s2 <- carpeta_con_mt("s2_511.SAFE")
  expect_error(
    procesar_multitemp(im_solo_s2, indices = "NDVI"),
    "No se proces\u00f3 ninguna\\. Usa procesar_escenas\\(\\)\\.$"
  )

  r_por_mes <- multitemp_silencioso(
    im_s2, indices = "NDVI", meses = "agosto",
    carpeta_salida = file.path(im_s2, "out_mes")
  )
  expect_identical(r_por_mes$estado$mision, "L8")

  r_por_lote <- multitemp_silencioso(
    im_s2, indices = "NDVI", lotes = n_oli,
    carpeta_salida = file.path(im_s2, "out_lote")
  )
  expect_identical(r_por_lote$estado$mision, "L8")
})

test_that("Etapa 3 (10, 11, 12): avisos unicos con texto exacto, zonas distintas y errores antes de crear carpetas", {
  # Dos escenas L7 y dos escenas L5 para comprobar que cada aviso/mensaje sale una sola vez
  im <- carpeta_con_mt("etm", "tm", "oli")
  copiar_escena_landsat_mt("etm", im, "etm2", fecha_vieja = "20180720", fecha_nueva = "20190723")
  copiar_escena_landsat_mt("tm",  im, "tm2",  fecha_vieja = "20100615", fecha_nueva = "20110618")

  avisos_def <- character(0)
  msgs_def <- testthat::capture_messages(
    withCallingHandlers(
      procesar_multitemp(im, indices = "todos", carpeta_salida = file.path(im, "out_def")),
      warning = function(w) {
        avisos_def <<- c(avisos_def, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
  )
  expect_identical(
    sum(trimws(msgs_def) == "Landsat 7 se ajusta con \"jensen2026\" en: NDVI, GNDVI, SAVI, EVI, NDMI. Sin ajuste: NDWI, MNDWI, NDTI, FAI."),
    1L
  )
  expect_identical(
    sum(avisos_def == "Landsat 4 y 5 se calculan sin ajuste. Al compararlos con otros Landsat, parte de la diferencia puede venir del sensor y no del terreno."),
    1L
  )
  expect_false(any(grepl("ATENCI\u00d3N:", avisos_def, fixed = TRUE)))
  expect_false(any(grepl("zonas distintas", avisos_def, fixed = TRUE)))

  # Solo MVI en L7: no hay nada que ajustar
  msgs_mvi <- testthat::capture_messages(
    suppressWarnings(procesar_multitemp(im, indices = "MVI", carpeta_salida = file.path(im, "out_mvi")))
  )
  expect_identical(sum(trimws(msgs_mvi) == "Landsat 7 se calcula sin ajuste en: MVI."), 1L)

  # Solo NDVI en L7: omite la parte "Sin ajuste"
  msgs_ndvi <- testthat::capture_messages(
    suppressWarnings(procesar_multitemp(im, indices = "NDVI", carpeta_salida = file.path(im, "out_ndvi")))
  )
  expect_identical(sum(trimws(msgs_ndvi) == "Landsat 7 se ajusta con \"jensen2026\" en: NDVI."), 1L)

  # metodo = "ninguno": avisa solo si hay mas de un grupo; no sale mensaje de L7 ni de L4/5
  avisos_ning <- character(0)
  msgs_ning <- testthat::capture_messages(
    withCallingHandlers(
      procesar_multitemp(im, indices = "NDVI", metodo = "ninguno", carpeta_salida = file.path(im, "out_ning")),
      warning = function(w) {
        avisos_ning <<- c(avisos_ning, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
  )
  expect_identical(
    sum(avisos_ning == "Con metodo = \"ninguno\" no se ajusta ninguna imagen. Al comparar sat\u00e9lites distintos, parte de la diferencia puede venir del sensor y no del terreno."),
    1L
  )
  expect_false(any(grepl("Landsat 7 se ajusta", msgs_ning, fixed = TRUE)))
  expect_false(any(grepl("Landsat 4 y 5 se calculan", avisos_ning, fixed = TRUE)))

  # Un solo grupo con metodo = "ninguno": no sale ese aviso
  im_oli_2 <- carpeta_con_mt("oli")
  copiar_escena_landsat_mt("oli", im_oli_2, "oli2", fecha_vieja = "20230825", fecha_nueva = "20230910")
  avisos_oli_ning <- testthat::capture_warnings(
    suppressMessages(procesar_multitemp(im_oli_2, indices = "NDVI", metodo = "ninguno"))
  )
  expect_false(any(grepl("Con metodo = \"ninguno\"", avisos_oli_ning, fixed = TRUE)))

  # Ajuste experimental de agua en L7: aviso ATENCION exacto una sola vez
  texto_atencion <- paste0(
    "ATENCI\u00d3N: activaste un ajuste experimental de los \u00edndices de agua de Landsat 7. ",
    "Estos coeficientes no se hicieron para agua: en una imagen real, los p\u00edxeles de agua con NDWI mayor que 0 ",
    "bajaron de 54 % a 10 % (de 54 % a 1 % con \"roy2016\"). No uses estos mapas para medir agua ni para reportar ",
    "resultados. Comp\u00e1ralos siempre con los que no tienen ajuste. Si encuentras una forma mejor de ajustarlos, ",
    "comp\u00e1rtela en la p\u00e1gina del proyecto."
  )
  avisos_exp <- testthat::capture_warnings(
    suppressMessages(procesar_multitemp(
      im, indices = "NDWI", armonizar_agua = "experimental",
      carpeta_salida = file.path(im, "out_exp")
    ))
  )
  expect_identical(sum(avisos_exp == texto_atencion), 1L)

  # "experimental" sin L7 o sin indices de agua: informa que no tuvo efecto y no lanza ATENCION
  avisos_sin_ef1 <- character(0)
  msgs_sin_ef1 <- testthat::capture_messages(
    withCallingHandlers(
      procesar_multitemp(im, indices = "NDVI", armonizar_agua = "experimental", carpeta_salida = file.path(im, "out_se1")),
      warning = function(w) {
        avisos_sin_ef1 <<- c(avisos_sin_ef1, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
  )
  expect_identical(
    sum(trimws(msgs_sin_ef1) == "No hay \u00edndices de agua de Landsat 7 que ajustar: armonizar_agua no tuvo efecto."),
    1L
  )
  expect_false(any(grepl("ATENCI\u00d3N:", avisos_sin_ef1, fixed = TRUE)))

  msgs_sin_ef2 <- testthat::capture_messages(
    suppressWarnings(procesar_multitemp(
      im_oli_2, indices = "NDWI", armonizar_agua = "experimental",
      carpeta_salida = file.path(im_oli_2, "out_se2")
    ))
  )
  expect_identical(
    sum(trimws(msgs_sin_ef2) == "No hay \u00edndices de agua de Landsat 7 que ajustar: armonizar_agua no tuvo efecto."),
    1L
  )

  # 11. Zonas distintas: sin poligono avisa y calcula las dos; con poligono no avisa; una zona sin poligono tampoco
  im_zonas <- carpeta_con_mt("oli")
  copiar_escena_landsat_mt(
    "etm", im_zonas, "etm_otra_zona",
    zona_vieja = "026047", zona_nueva = "020049"
  )
  avisos_z <- character(0)
  res_z <- withCallingHandlers(
    suppressMessages(procesar_multitemp(im_zonas, indices = "NDVI", carpeta_salida = file.path(im_zonas, "out_z1"))),
    warning = function(w) {
      avisos_z <<- c(avisos_z, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_identical(res_z$estado$estado, c("lista", "lista"))
  expect_identical(
    sum(avisos_z == "Las im\u00e1genes son de zonas distintas (020049, 026047) y no diste un pol\u00edgono: en la tabla quedan lugares diferentes. No compares esas filas entre s\u00ed."),
    1L
  )

  pol <- zona_de_prueba_mt()
  avisos_z_pol <- testthat::capture_warnings(
    suppressMessages(procesar_multitemp(
      im_zonas, poligono = pol, indices = "NDVI",
      carpeta_salida = file.path(im_zonas, "out_z2")
    ))
  )
  expect_false(any(grepl("zonas distintas", avisos_z_pol, fixed = TRUE)))

  # 12. Errores de argumentos salen antes de buscar imagenes y antes de crear carpeta_salida
  dir_no_crear <- file.path(im, "CARPETA_QUE_NO_DEBE_CREARSE")
  ruta_inexistente <- file.path(im, "no_existe_esta_carpeta")

  expect_error(
    procesar_multitemp(ruta_inexistente, armonizar_agua = TRUE, carpeta_salida = dir_no_crear),
    paste0(
      "^El ajuste de agua es un experimento y puede borrar agua de tus mapas\\. ",
      "No se calcul\u00f3 nada\\. Si quieres probarlo de todos modos, escribe armonizar_agua = \"experimental\"\\.$"
    )
  )
  expect_false(dir.exists(dir_no_crear))

  expect_error(
    procesar_multitemp(ruta_inexistente, armonizar_agua = "EXPERIMENTAL", carpeta_salida = dir_no_crear),
    "^No entend\u00ed el valor de 'armonizar_agua'\\. D\u00e9jalo en FALSE\\.$"
  )
  expect_false(dir.exists(dir_no_crear))

  expect_error(
    procesar_multitemp(
      ruta_inexistente, metodo = "ninguno", armonizar_agua = "experimental",
      carpeta_salida = dir_no_crear
    ),
    "^Pediste no ajustar nada \\(metodo = \"ninguno\"\\) y tambi\u00e9n ajustar el agua\\. Quita una de las dos opciones\\.$"
  )
  expect_false(dir.exists(dir_no_crear))

  expect_error(
    procesar_multitemp(ruta_inexistente, metodo = "otro", carpeta_salida = dir_no_crear),
    "No reconozco el m\u00e9todo de armonizaci\u00f3n \"otro\"\\. Elige"
  )
  for (malo in list(NA, NULL, 1, c("roy2016", "ninguno"))) {
    expect_error(
      procesar_multitemp(ruta_inexistente, metodo = malo, carpeta_salida = dir_no_crear),
      "^No reconozco el valor de 'metodo'\\. Elige \"jensen2026\", \"roy2016\" o \"ninguno\"\\.$"
    )
  }
  expect_false(dir.exists(dir_no_crear))

  expect_error(
    procesar_multitemp(ruta_inexistente, meses = "feb", carpeta_salida = dir_no_crear),
    "No entend\u00ed el valor de 'meses'"
  )
  expect_false(dir.exists(dir_no_crear))

  for (prohibido in c("nir", "excluir_sin_clasificar", "conservar_sombras", "ocho_bits", "combinacion")) {
    args_mal <- c(
      list(escenas = ruta_inexistente, carpeta_salida = dir_no_crear),
      stats::setNames(list(TRUE), prohibido)
    )
    err_opt <- tryCatch(do.call(procesar_multitemp, args_mal), error = function(e) conditionMessage(e))
    expect_match(err_opt, paste0("^procesar_multitemp\\(\\) no conoce el argumento '", prohibido, "'\\."))
    expect_match(
      err_opt,
      "Las opciones adicionales son 'lotes', 'nucleos', 'excluir_aerosol', 'buffer_interno', 'min_pixeles_validos', 'min_porcentaje_valido'\\.",
      perl = TRUE
    )
    expect_false(grepl("procesar_escenas", err_opt, fixed = TRUE))
    expect_false(dir.exists(dir_no_crear))
  }
})

test_that("Etapa 3 (13): con dos nucleos la tabla es igual a la de un nucleo", {
  skip_on_cran()
  skip_if(
    exists(".__DEVTOOLS__", envir = asNamespace("Respectrales"), inherits = FALSE),
    "necesita el paquete instalado"
  )
  im <- carpeta_con_mt("oli", "etm", "tm")
  z <- zona_de_prueba_mt(id = "Ca\u00f1ada")
  uno <- multitemp_silencioso(im, poligono = z, indices = "vegetacion", carpeta_salida = file.path(im, "RES_1"))
  dos <- multitemp_silencioso(im, poligono = z, indices = "vegetacion", carpeta_salida = file.path(im, "RES_2"), nucleos = 2)
  expect_identical(dos$estado$estado, c("lista", "lista", "lista"))
  dos$resumen$archivo <- sub("RES_2", "RES_1", dos$resumen$archivo, fixed = TRUE)
  expect_equal(dos$resumen, uno$resumen)
})
