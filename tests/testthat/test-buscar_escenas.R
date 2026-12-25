ruta_fixture <- function(...) {
  testthat::test_path("fixtures", ...)
}

copiar_carpeta <- function(origen, destino_padre, nombre = basename(origen)) {
  dest <- file.path(destino_padre, nombre)
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  archivos <- list.files(origen, full.names = TRUE)
  file.copy(archivos, dest, recursive = TRUE)
  dest
}

test_that("encuentra todos los sensores, llena columnas y lee MTL por grupo", {
  raiz <- tempfile("esc_todos_")
  dir.create(raiz, recursive = TRUE)
  on.exit(unlink(raiz, recursive = TRUE, force = TRUE), add = TRUE)

  copiar_carpeta(ruta_fixture("l4"), raiz)
  copiar_carpeta(ruta_fixture("l5"), raiz)
  copiar_carpeta(ruta_fixture("l7"), raiz)
  copiar_carpeta(ruta_fixture("l8"), raiz)
  copiar_carpeta(ruta_fixture("l9"), raiz)
  copiar_carpeta(ruta_fixture("s2"), raiz)
  file.copy(ruta_fixture("s2.zip"), file.path(raiz, "s2.zip"))

  res <- suppressMessages(buscar_escenas(raiz))

  expect_s3_class(res, "data.frame")
  expect_identical(
    names(res),
    c("n", "fecha", "satelite", "mision", "grupo", "zona", "escena", "formato", "ruta")
  )
  expect_identical(nrow(res), 7L)
  expect_identical(res$n, 1:7)
  expect_s3_class(res$fecha, "Date")
  expect_identical(
    res$fecha,
    as.Date(c(
      "1990-05-10", "2010-06-15", "2018-07-20", "2023-08-25",
      "2024-03-15", "2024-04-01", "2024-05-05"
    ))
  )
  expect_identical(
    res$satelite,
    c("Landsat", "Landsat", "Landsat", "Landsat", "Landsat", "Sentinel-2", "Sentinel-2")
  )
  expect_identical(res$mision, c("L4", "L5", "L7", "L8", "L9", "S2A", "S2B"))
  expect_identical(res$grupo, c("TM", "TM", "ETM", "OLI", "OLI", "S2", "S2"))
  expect_identical(
    res$zona,
    c("026047", "026047", "026047", "026047", "027048", "T14QMG", "T14QMH")
  )
  # Confirma que se ley\u00f3 PRODUCT_CONTENTS (L2SP/L2SR) y no LEVEL1_PROCESSING_RECORD (L1TP)
  expect_identical(
    res$escena[1:5],
    c(
      "LT04_L2SP_026047_19900510_20200915_02_T1",
      "LT05_L2SP_026047_20100615_20200824_02_T1",
      "LE07_L2SR_026047_20180720_20200830_02_T1",
      "LC08_L2SP_026047_20230825_20230902_02_T1",
      "LC09_L2SP_027048_20240315_20240317_02_T1"
    )
  )
  expect_identical(
    res$escena[6:7],
    c(
      "S2A_MSIL2A_20240401T171901_N0510_R012_T14QMG_20240401T215412",
      "S2B_MSIL2A_20240505T171901_N0510_R012_T14QMH_20240505T215412"
    )
  )
  expect_identical(
    res$formato,
    c("carpeta", "carpeta", "carpeta", "carpeta", "carpeta", "carpeta", "zip")
  )
  expect_false(any(grepl("\\\\", res$ruta)))
})

test_that("lee .tar, .tar.gz (informando que puede tardar) y .zip por separado", {
  d_tar <- tempfile("solo_tar_")
  d_tgz <- tempfile("solo_tgz_")
  dir.create(d_tar, recursive = TRUE)
  dir.create(d_tgz, recursive = TRUE)
  on.exit(unlink(c(d_tar, d_tgz), recursive = TRUE, force = TRUE), add = TRUE)

  file.copy(ruta_fixture("l8.tar"), file.path(d_tar, "l8.tar"))
  res_tar <- suppressMessages(buscar_escenas(d_tar))
  expect_identical(nrow(res_tar), 1L)
  expect_identical(res_tar$formato, "tar")
  expect_identical(res_tar$mision, "L8")
  expect_identical(res_tar$grupo, "OLI")

  file.copy(ruta_fixture("l8.tar.gz"), file.path(d_tgz, "l8.tar.gz"))
  cap_tgz <- new.env(parent = emptyenv())
  cap_tgz$msgs <- character(0)
  res_tgz <- withCallingHandlers(
    buscar_escenas(d_tgz),
    message = function(m) {
      cap_tgz$msgs <- c(cap_tgz$msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_true(any(grepl("puede tardar", cap_tgz$msgs)))
  expect_true(any(grepl("L8: 1", cap_tgz$msgs)))
  expect_identical(nrow(res_tgz), 1L)
  expect_identical(res_tgz$formato, "tar.gz")
  expect_identical(res_tgz$mision, "L8")
})

test_that("deduplica con prioridad carpeta > tar/zip > tar.gz e informa", {
  raiz <- tempfile("esc_dup_")
  dir.create(raiz, recursive = TRUE)
  on.exit(unlink(raiz, recursive = TRUE, force = TRUE), add = TRUE)

  copiar_carpeta(ruta_fixture("l8"), raiz)
  file.copy(ruta_fixture("l8.tar"), file.path(raiz, "l8.tar"))
  file.copy(ruta_fixture("l8.tar.gz"), file.path(raiz, "l8.tar.gz"))
  copiar_carpeta(ruta_fixture("s2"), raiz)
  file.copy(ruta_fixture("s2_dup.zip"), file.path(raiz, "s2_dup.zip"))

  cap <- new.env(parent = emptyenv())
  cap$msgs <- character(0)
  res <- withCallingHandlers(
    buscar_escenas(raiz),
    message = function(m) {
      cap$msgs <- c(cap$msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )

  expect_identical(nrow(res), 2L)
  expect_identical(res$mision, c("L8", "S2A"))
  expect_identical(res$formato, c("carpeta", "carpeta"))
  expect_true(any(grepl("l8\\.tar", cap$msgs) & grepl("repetida", cap$msgs)))
  expect_true(any(grepl("l8\\.tar\\.gz", cap$msgs) & grepl("repetida", cap$msgs)))
  expect_true(any(grepl("s2_dup\\.zip", cap$msgs) & grepl("repetida", cap$msgs)))

  # Sin carpeta descomprimida, gana .tar sobre .tar.gz
  raiz2 <- tempfile("esc_dup2_")
  dir.create(raiz2, recursive = TRUE)
  on.exit(unlink(raiz2, recursive = TRUE, force = TRUE), add = TRUE)
  file.copy(ruta_fixture("l8.tar"), file.path(raiz2, "l8.tar"))
  file.copy(ruta_fixture("l8.tar.gz"), file.path(raiz2, "l8.tar.gz"))

  res2 <- suppressMessages(buscar_escenas(raiz2))
  expect_identical(nrow(res2), 1L)
  expect_identical(res2$formato, "tar")
})

test_that("n no cambia al filtrar por sensor o fecha y se incluyen extremos", {
  raiz <- tempfile("esc_filt_")
  dir.create(raiz, recursive = TRUE)
  on.exit(unlink(raiz, recursive = TRUE, force = TRUE), add = TRUE)

  copiar_carpeta(ruta_fixture("l5"), raiz)
  copiar_carpeta(ruta_fixture("l8"), raiz)
  copiar_carpeta(ruta_fixture("l9"), raiz)
  copiar_carpeta(ruta_fixture("s2"), raiz)
  file.copy(ruta_fixture("s2.zip"), file.path(raiz, "s2.zip"))

  todas <- suppressMessages(buscar_escenas(raiz))
  expect_identical(todas$n, 1:5)
  # Orden esperado: 1=L5(2010-06-15), 2=L8(2023-08-25), 3=L9(2024-03-15),
  #                 4=S2A(2024-04-01), 5=S2B(2024-05-05)

  solo_s2 <- suppressMessages(buscar_escenas(raiz, sensor = "Sentinel2"))
  expect_identical(solo_s2$n, c(4L, 5L))
  expect_identical(solo_s2$mision, c("S2A", "S2B"))

  solo_l <- suppressMessages(buscar_escenas(raiz, sensor = "LANDSAT"))
  expect_identical(solo_l$n, c(1L, 2L, 3L))

  rango <- suppressMessages(buscar_escenas(
    raiz,
    fecha_inicio = "2023-08-25",
    fecha_fin = as.Date("2024-04-01")
  ))
  expect_identical(rango$n, c(2L, 3L, 4L))
  expect_identical(
    rango$fecha,
    as.Date(c("2023-08-25", "2024-03-15", "2024-04-01"))
  )

  # Filtro sin coincidencias conserva tipos
  ninguna <- suppressMessages(buscar_escenas(
    raiz,
    fecha_inicio = "2025-01-01",
    fecha_fin = "2025-12-31"
  ))
  expect_identical(nrow(ninguna), 0L)
  expect_s3_class(ninguna$fecha, "Date")
  expect_type(ninguna$n, "integer")
})

test_that("subcarpetas = FALSE no entra a niveles profundos pero s\u00ed lee la propia escena", {
  raiz <- tempfile("esc_sub_")
  dir.create(file.path(raiz, "nivel1", "profundo"), recursive = TRUE)
  dir.create(file.path(raiz, "RES_resultados"), recursive = TRUE)
  on.exit(unlink(raiz, recursive = TRUE, force = TRUE), add = TRUE)

  # Directamente en raiz: l8 descomprimida (nivel 1) y s2.zip
  copiar_carpeta(ruta_fixture("l8"), raiz)
  file.copy(ruta_fixture("s2.zip"), file.path(raiz, "s2.zip"))
  # En niveles mas profundos: l9 y l7 dentro de nivel1/profundo, y s2_dup.zip en nivel1
  copiar_carpeta(ruta_fixture("l9"), file.path(raiz, "nivel1", "profundo"))
  file.copy(ruta_fixture("s2_dup.zip"), file.path(raiz, "nivel1", "s2_dup.zip"))
  # Dentro de RES_: siempre ignorada
  copiar_carpeta(ruta_fixture("l5"), file.path(raiz, "RES_resultados"))

  res_false <- suppressMessages(buscar_escenas(raiz, subcarpetas = FALSE))
  expect_identical(res_false$mision, c("L8", "S2B"))

  res_true <- suppressMessages(buscar_escenas(raiz, subcarpetas = TRUE))
  expect_identical(res_true$mision, c("L8", "L9", "S2A", "S2B"))
  expect_false("L5" %in% res_true$mision)

  # Cuando carpeta es ella misma una escena descomprimida
  dir_l8 <- file.path(raiz, "l8")
  res_propia_l8 <- suppressMessages(buscar_escenas(dir_l8, subcarpetas = FALSE))
  expect_identical(nrow(res_propia_l8), 1L)
  expect_identical(res_propia_l8$mision, "L8")
  expect_identical(res_propia_l8$formato, "carpeta")

  dir_s2 <- copiar_carpeta(ruta_fixture("s2"), raiz, "mi_escena_s2")
  res_propia_s2 <- suppressMessages(buscar_escenas(dir_s2, subcarpetas = FALSE))
  expect_identical(nrow(res_propia_s2), 1L)
  expect_identical(res_propia_s2$mision, "S2A")
  expect_identical(res_propia_s2$formato, "carpeta")
})

test_that("archivos da\u00f1ados, L1C, L1TP y C1 se omiten con aviso; ajenos sin aviso", {
  raiz <- tempfile("esc_malos_")
  dir.create(raiz, recursive = TRUE)
  on.exit(unlink(raiz, recursive = TRUE, force = TRUE), add = TRUE)

  copiar_carpeta(ruta_fixture("l8"), raiz)
  file.copy(ruta_fixture("s2.zip"), file.path(raiz, "s2.zip"))
  file.copy(ruta_fixture("malo.zip"), file.path(raiz, "malo.zip"))
  file.copy(ruta_fixture("s2_l1c.zip"), file.path(raiz, "s2_l1c.zip"))
  file.copy(ruta_fixture("ajeno.zip"), file.path(raiz, "ajeno.zip"))

  # .tar da\u00f1ado y .tar ajeno (sin MTL, debe ignorarse sin aviso)
  writeBin(charToRaw("no es un tar"), file.path(raiz, "roto.tar"))
  file.copy(ruta_fixture("ajeno.tar"), file.path(raiz, "ajeno.tar"))

  # Landsat L1TP y Collection 1
  dir_l1 <- file.path(raiz, "l8_l1")
  dir.create(dir_l1)
  writeLines(c(
    "GROUP = LANDSAT_METADATA_FILE",
    "  GROUP = PRODUCT_CONTENTS",
    '    LANDSAT_PRODUCT_ID = "LC08_L1TP_026047_20230825_20230902_02_T1"',
    '    PROCESSING_LEVEL = "L1TP"',
    '    COLLECTION_NUMBER = "02"',
    "  END_GROUP = PRODUCT_CONTENTS",
    "END_GROUP = LANDSAT_METADATA_FILE"
  ), file.path(dir_l1, "l8_l1_MTL.txt"))

  dir_c1 <- file.path(raiz, "l8_c1")
  dir.create(dir_c1)
  writeLines(c(
    "GROUP = L1_METADATA_FILE",
    "  GROUP = PRODUCT_METADATA",
    '    DATA_TYPE = "L1TP"',
    '    COLLECTION_NUMBER = "01"',
    "  END_GROUP = PRODUCT_METADATA",
    "END_GROUP = L1_METADATA_FILE"
  ), file.path(dir_c1, "l8_c1_MTL.txt"))

  # Carpeta Sentinel-2 L1C descomprimida
  dir_s2_l1c <- file.path(raiz, "s2_l1c_dir")
  dir.create(dir_s2_l1c)
  writeLines(c(
    '<?xml version="1.0" encoding="UTF-8"?>',
    "<Level-1C_User_Product><PROCESSING_LEVEL>Level-1C</PROCESSING_LEVEL></Level-1C_User_Product>"
  ), file.path(dir_s2_l1c, "MTD_MSIL1C.xml"))

  cap <- new.env(parent = emptyenv())
  cap$avisos <- character(0)
  res <- withCallingHandlers(
    suppressMessages(buscar_escenas(raiz)),
    warning = function(w) {
      cap$avisos <- c(cap$avisos, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  expect_identical(nrow(res), 2L)
  expect_identical(res$mision, c("L8", "S2B"))
  expect_true(any(grepl("malo\\.zip", cap$avisos)))
  expect_true(any(grepl("s2_l1c\\.zip", cap$avisos)))
  expect_true(any(grepl("s2_l1c_dir/MTD_MSIL1C\\.xml", cap$avisos)))
  expect_true(any(grepl("roto\\.tar", cap$avisos)))
  expect_true(any(grepl("l8_l1_MTL\\.txt", cap$avisos)))
  expect_true(any(grepl("l8_c1_MTL\\.txt", cap$avisos)))
  expect_false(any(grepl("ajeno\\.zip", cap$avisos)))
  expect_false(any(grepl("ajeno\\.tar", cap$avisos)))
})

test_that("carpeta vac\u00eda devuelve cero filas conservando tipos y avisa con mensaje", {
  vacia <- tempfile("esc_vacia_")
  dir.create(vacia, recursive = TRUE)
  on.exit(unlink(vacia, recursive = TRUE, force = TRUE), add = TRUE)

  expect_message(
    res <- buscar_escenas(vacia),
    "No encontr\u00e9 escenas"
  )
  expect_s3_class(res, "data.frame")
  expect_identical(nrow(res), 0L)
  expect_identical(
    names(res),
    c("n", "fecha", "satelite", "mision", "grupo", "zona", "escena", "formato", "ruta")
  )
  expect_type(res$n, "integer")
  expect_s3_class(res$fecha, "Date")
  expect_type(res$satelite, "character")
  expect_type(res$mision, "character")
  expect_type(res$grupo, "character")
  expect_type(res$zona, "character")
  expect_type(res$escena, "character")
  expect_type(res$formato, "character")
  expect_type(res$ruta, "character")
})

test_that("funciona con rutas que tienen espacios y acentos", {
  base_tmp <- tempfile("esp_")
  dir_acentos <- file.path(
    base_tmp,
    "im\u00e1genes satelitales a\u00f1o 2024"
  )
  dir.create(dir_acentos, recursive = TRUE)
  on.exit(unlink(base_tmp, recursive = TRUE, force = TRUE), add = TRUE)

  copiar_carpeta(ruta_fixture("l9"), dir_acentos, "escena regi\u00f3n norte")
  file.copy(
    ruta_fixture("l8.tar"),
    file.path(dir_acentos, "escena l8 con ac\u00e9nto.tar")
  )
  file.copy(
    ruta_fixture("s2.zip"),
    file.path(dir_acentos, "escena s2 con \u00f1.zip")
  )

  res <- suppressMessages(buscar_escenas(dir_acentos))
  expect_identical(nrow(res), 3L)
  expect_identical(res$mision, c("L8", "L9", "S2B"))
  expect_identical(res$formato, c("tar", "carpeta", "zip"))
})

test_that("argumentos inv\u00e1lidos producen errores claros sin llamada interna", {
  raiz <- tempfile("esc_err_")
  dir.create(raiz, recursive = TRUE)
  on.exit(unlink(raiz, recursive = TRUE, force = TRUE), add = TRUE)

  expect_error(
    buscar_escenas(file.path(raiz, "no_existe")),
    "La carpeta no existe"
  )
  expect_error(
    buscar_escenas(raiz, sensor = "modis"),
    "no es v\u00e1lido"
  )
  expect_error(
    buscar_escenas(raiz, fecha_inicio = "2024-06-01", fecha_fin = "2024-01-01"),
    "posterior"
  )
  expect_error(
    buscar_escenas(raiz, fecha_inicio = "2024-02-30"),
    "No entend\u00ed la fecha"
  )
  expect_error(
    buscar_escenas(raiz, fecha_fin = "marzo-2024"),
    "No entend\u00ed la fecha"
  )
  expect_error(
    buscar_escenas(raiz, subcarpetas = NA),
    "TRUE o FALSE"
  )

  cond <- tryCatch(
    buscar_escenas(raiz, sensor = "modis"),
    error = function(e) e
  )
  expect_null(conditionCall(cond))
})

test_that("no deja archivos en la carpeta del usuario ni en la temporal", {
  raiz <- tempfile("esc_limpio_")
  dir.create(raiz, recursive = TRUE)
  on.exit(unlink(raiz, recursive = TRUE, force = TRUE), add = TRUE)

  file.copy(ruta_fixture("l8.tar"), file.path(raiz, "l8.tar"))
  file.copy(ruta_fixture("l8.tar.gz"), file.path(raiz, "l8.tar.gz"))
  file.copy(ruta_fixture("s2.zip"), file.path(raiz, "s2.zip"))

  antes_usuario <- sort(list.files(raiz, recursive = TRUE, all.files = TRUE))
  antes_tmp <- sort(list.files(tempdir(), pattern = "^respectrales_mtl_"))

  suppressMessages(buscar_escenas(raiz))

  despues_usuario <- sort(list.files(raiz, recursive = TRUE, all.files = TRUE))
  despues_tmp <- sort(list.files(tempdir(), pattern = "^respectrales_mtl_"))

  expect_identical(despues_usuario, antes_usuario)
  expect_identical(despues_tmp, antes_tmp)
})

test_that("zona faltante en Landsat devuelve NA_character_, conserva escena y avisa", {
  raiz <- tempfile("esc_zona_l_")
  dir_l <- file.path(raiz, "l8_sin_zona")
  dir.create(dir_l, recursive = TRUE)
  on.exit(unlink(raiz, recursive = TRUE, force = TRUE), add = TRUE)

  writeLines(c(
    "GROUP = LANDSAT_METADATA_FILE",
    "  GROUP = PRODUCT_CONTENTS",
    '    LANDSAT_PRODUCT_ID = "LC08_L2SP_SINZONA_20230825_20230902_02_T1"',
    '    PROCESSING_LEVEL = "L2SP"',
    '    COLLECTION_NUMBER = "02"',
    "  END_GROUP = PRODUCT_CONTENTS",
    "  GROUP = IMAGE_ATTRIBUTES",
    '    SPACECRAFT_ID = "LANDSAT_8"',
    '    SENSOR_ID = "OLI_TIRS"',
    "    DATE_ACQUIRED = 2023-08-25",
    "  END_GROUP = IMAGE_ATTRIBUTES",
    "END_GROUP = LANDSAT_METADATA_FILE"
  ), file.path(dir_l, "l8_sin_zona_MTL.txt"))

  expect_warning(
    res <- suppressMessages(buscar_escenas(raiz)),
    "zona"
  )
  expect_identical(nrow(res), 1L)
  expect_identical(res$mision, "L8")
  expect_identical(res$zona, NA_character_)
})

test_that("zona faltante en Sentinel-2 devuelve NA_character_, conserva escena y avisa", {
  raiz <- tempfile("esc_zona_s2_")
  dir_s2 <- file.path(raiz, "s2_sin_zona")
  dir.create(dir_s2, recursive = TRUE)
  on.exit(unlink(raiz, recursive = TRUE, force = TRUE), add = TRUE)

  writeLines(c(
    '<?xml version="1.0" encoding="UTF-8"?>',
    "<Level-2A_User_Product>",
    "  <PRODUCT_START_TIME>2024-04-01T17:19:01.024Z</PRODUCT_START_TIME>",
    "  <PRODUCT_URI>S2A_MSIL2A_20240401_SINTESELA.SAFE</PRODUCT_URI>",
    "  <PROCESSING_LEVEL>Level-2A</PROCESSING_LEVEL>",
    "  <SPACECRAFT_NAME>Sentinel-2A</SPACECRAFT_NAME>",
    "</Level-2A_User_Product>"
  ), file.path(dir_s2, "MTD_MSIL2A.xml"))

  expect_warning(
    res <- suppressMessages(buscar_escenas(raiz)),
    "zona"
  )
  expect_identical(nrow(res), 1L)
  expect_identical(res$mision, "S2A")
  expect_identical(res$zona, NA_character_)
})

test_that("informa el avance con porcentaje al leer .tar, .tar.gz, .tgz y .zip", {
  raiz <- tempfile("esc_avance_comp_")
  dir.create(raiz, recursive = TRUE)
  on.exit(unlink(raiz, recursive = TRUE, force = TRUE), add = TRUE)

  file.copy(ruta_fixture("l8.tar"), file.path(raiz, "a_l8.tar"))
  file.copy(ruta_fixture("l8.tar.gz"), file.path(raiz, "b_l8.tar.gz"))
  file.copy(ruta_fixture("l8.tar.gz"), file.path(raiz, "c_l8.tgz"))
  file.copy(ruta_fixture("s2.zip"), file.path(raiz, "d_s2.zip"))

  cap <- new.env(parent = emptyenv())
  cap$msgs <- character(0)
  res <- withCallingHandlers(
    buscar_escenas(raiz),
    message = function(m) {
      cap$msgs <- c(cap$msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )

  expect_identical(nrow(res), 2L)
  expect_true(any(grepl("Leyendo 1 de 4 \\(25 %\\): a_l8\\.tar", cap$msgs)))
  expect_true(any(
    grepl("Leyendo 2 de 4 \\(50 %\\): b_l8\\.tar\\.gz", cap$msgs) &
      grepl("puede tardar", cap$msgs)
  ))
  expect_true(any(
    grepl("Leyendo 3 de 4 \\(75 %\\): c_l8\\.tgz", cap$msgs) &
      grepl("puede tardar", cap$msgs)
  ))
  expect_true(any(grepl("Leyendo 4 de 4 \\(100 %\\): d_s2\\.zip", cap$msgs)))
})

test_that("lee un .tar en formato PAX sin confundir el encabezado con el MTL", {
  raiz <- tempfile("esc_pax_")
  dir.create(raiz, recursive = TRUE)
  on.exit(unlink(raiz, recursive = TRUE, force = TRUE), add = TRUE)

  file.copy(ruta_fixture("l8_pax.tar"), file.path(raiz, "l8_pax.tar"))

  expect_no_warning(
    res <- suppressMessages(buscar_escenas(raiz))
  )
  expect_identical(nrow(res), 1L)
  expect_identical(res$mision, "L8")
  expect_identical(res$grupo, "OLI")
  expect_identical(res$zona, "026047")
  expect_identical(res$escena, "LC08_L2SP_026047_20230825_20230902_02_T1")
  expect_identical(res$formato, "tar")
})

test_that("un .tar cortado a la mitad se omite con aviso aunque el MTL est\u00e9 al inicio", {
  raiz <- tempfile("esc_cortado_")
  dir.create(raiz, recursive = TRUE)
  on.exit(unlink(raiz, recursive = TRUE, force = TRUE), add = TRUE)

  # Escena v\u00e1lida acompa\u00f1ando al .tar cortado
  file.copy(ruta_fixture("s2.zip"), file.path(raiz, "s2.zip"))

  # Cortar l8_pax.tar exactamente a la mitad (el MTL ya est\u00e1 completo en la primera mitad)
  ruta_pax <- ruta_fixture("l8_pax.tar")
  bytes <- readBin(ruta_pax, what = "raw", n = file.info(ruta_pax)$size)
  mitad <- bytes[seq_len(as.integer(length(bytes) / 2L))]
  writeBin(mitad, file.path(raiz, "cortado.tar"))

  expect_warning(
    res <- suppressMessages(buscar_escenas(raiz)),
    "cortado\\.tar"
  )
  expect_identical(nrow(res), 1L)
  expect_identical(res$mision, "S2B")
})

test_that("los nombres de fila coinciden con la columna n tambi\u00e9n al filtrar", {
  raiz <- tempfile("esc_rownames_")
  dir.create(raiz, recursive = TRUE)
  on.exit(unlink(raiz, recursive = TRUE, force = TRUE), add = TRUE)

  copiar_carpeta(ruta_fixture("l5"), raiz)
  copiar_carpeta(ruta_fixture("l8"), raiz)
  copiar_carpeta(ruta_fixture("l9"), raiz)
  copiar_carpeta(ruta_fixture("s2"), raiz)
  file.copy(ruta_fixture("s2.zip"), file.path(raiz, "s2.zip"))

  todas <- suppressMessages(buscar_escenas(raiz))
  expect_identical(rownames(todas), as.character(todas$n))
  expect_identical(rownames(todas), c("1", "2", "3", "4", "5"))

  solo_s2 <- suppressMessages(buscar_escenas(raiz, sensor = "sentinel2"))
  expect_identical(solo_s2$n, c(4L, 5L))
  expect_identical(rownames(solo_s2), c("4", "5"))
  expect_identical(rownames(solo_s2), as.character(solo_s2$n))

  rango <- suppressMessages(buscar_escenas(
    raiz,
    fecha_inicio = "2023-08-25",
    fecha_fin = "2024-04-01"
  ))
  expect_identical(rango$n, c(2L, 3L, 4L))
  expect_identical(rownames(rango), c("2", "3", "4"))
  expect_identical(rownames(rango), as.character(rango$n))
})

test_that("la columna satelite distingue Landsat (TM, ETM, OLI) y Sentinel-2 (S2)", {
  raiz <- tempfile("esc_satelite_")
  dir.create(raiz, recursive = TRUE)
  on.exit(unlink(raiz, recursive = TRUE, force = TRUE), add = TRUE)

  copiar_carpeta(ruta_fixture("l5"), raiz)
  copiar_carpeta(ruta_fixture("l7"), raiz)
  copiar_carpeta(ruta_fixture("l8"), raiz)
  copiar_carpeta(ruta_fixture("s2"), raiz)

  res <- suppressMessages(buscar_escenas(raiz))
  expect_identical(which(names(res) == "satelite"), 3L)
  expect_type(res$satelite, "character")
  expect_identical(res$grupo, c("TM", "ETM", "OLI", "S2"))
  expect_identical(res$satelite, c("Landsat", "Landsat", "Landsat", "Sentinel-2"))
})
