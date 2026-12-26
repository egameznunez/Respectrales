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
