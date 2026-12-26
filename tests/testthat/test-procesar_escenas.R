ruta_esc <- function(...) testthat::test_path("fixtures", "esc", ...)

# Carpeta de imágenes propia de cada prueba, con espacio y acento en la ruta
carpeta_con <- function(..., entorno = parent.frame()) {
  d <- tempfile("im\u00e1genes ")
  dir.create(d)
  do.call(on.exit, list(bquote(unlink(.(d), recursive = TRUE, force = TRUE)), add = TRUE), envir = entorno)
  for (f in c(...)) file.copy(ruta_esc(f), d, recursive = TRUE)
  normalizePath(d, winslash = "/")
}

procesar <- function(...) suppressWarnings(suppressMessages(procesar_escenas(...)))

# Segunda fecha de Landsat 8 a partir de la imagen de prueba
otra_fecha <- function(carpeta, nueva = "20230910", nombre = "oli2") {
  dir.create(file.path(carpeta, nombre))
  for (f in list.files(ruta_esc("oli"), full.names = TRUE)) {
    destino <- file.path(carpeta, nombre, gsub("20230825", nueva, basename(f)))
    if (grepl("_MTL.txt$", f)) {
      txt <- readLines(f, warn = FALSE)
      guion <- paste(substring(nueva, c(1, 5, 7), c(4, 6, 8)), collapse = "-")
      writeLines(gsub("2023-08-25", guion, gsub("20230825", nueva, txt)), destino)
    } else {
      file.copy(f, destino)
    }
  }
  invisible(NULL)
}

# Lo mismo que hace R cuando la persona oprime Esc
interrumpir <- function() {
  signalCondition(structure(list(message = "", call = NULL), class = c("interrupt", "condition")))
}

archivos_de <- function(carpeta) {
  f <- list.files(carpeta, recursive = TRUE, full.names = TRUE)
  f <- f[!grepl("/lote_[^/]*$", f)]
  stats::setNames(unname(tools::md5sum(f)), substring(f, nchar(carpeta) + 2L))
}

cuadro <- function(x1, x2, y1, y2, id = "zona 1") {
  p <- terra::vect(
    sprintf("POLYGON ((%1$f %3$f, %2$f %3$f, %2$f %4$f, %1$f %4$f, %1$f %3$f))", x1, x2, y1, y2),
    crs = terra::crs(terra::rast(list.files(ruta_esc("oli"), "SR_B4", full.names = TRUE)))
  )
  p$id_unidad <- id
  p
}

zona_de_prueba <- function(encoger = 5, id = "zona 1") {
  e <- as.vector(terra::ext(terra::rast(list.files(ruta_esc("oli"), "SR_B4", full.names = TRUE))))
  m <- encoger * 30
  cuadro(e[1] + m, e[2] - m, e[3] + m, e[4] - m, id)
}

test_that("guarda lo mismo que las funciones por separado", {
  for (caso in list(
    list("oli", c("vegetacion", "MVI"), "infrarrojo"),
    list("etm", "agua", "color_verdadero"),
    list("s2_511.SAFE", c("NDVI", "NDMI", "MMRI"), c("urbano", "color_verdadero"))
  )) {
    im <- carpeta_con(caso[[1]])
    junto <- file.path(im, "RES_junto")
    aparte <- file.path(im, "RES_aparte")
    res <- procesar(im, indices = caso[[2]], combinacion = caso[[3]], carpeta_salida = junto, ocho_bits = TRUE,
      min_pixeles_validos = 5)
    suppressWarnings(suppressMessages({
      esc <- leer_escenas(im)
      tabla <- resultados(calcular_indices(esc, caso[[2]]), aparte, min_pixeles_validos = 5)
      combinar_bandas(esc, caso[[3]], ocho_bits = TRUE, carpeta_salida = aparte)
    }))
    a <- archivos_de(junto)
    b <- archivos_de(aparte)
    expect_setequal(names(a), names(b))
    # El .aux.xml lleva la hora del proceso
    iguales <- names(a)[!grepl("aux[.]xml$", names(a))]
    expect_identical(a[iguales], b[iguales])
    tabla$archivo <- sub("RES_aparte", "RES_junto", tabla$archivo, fixed = TRUE)
    expect_equal(as.data.frame(res$resumen), as.data.frame(tabla))
    expect_identical(res$estado$estado, "lista")
    expect_false(any(grepl("^lote_", list.files(junto, recursive = TRUE))))
  }
})

test_that("elige por n\u00famero, fecha y nombre", {
  tabla <- data.frame(
    n = c(1L, 2L, 4L), fecha = as.Date(c("2020-01-01", "2020-01-01", "2021-05-06")),
    escena = c("LC08_A", "LC08_B", "S2A_C.SAFE"), ruta = c("x/LC08_A.tar", "x/LC08_B.tar.gz", "x/descarga.zip"),
    stringsAsFactors = FALSE
  )
  cuales <- function(l) elegir_lotes(tabla, l)$n
  expect_identical(cuales(TRUE), c(1L, 2L, 4L))
  expect_identical(cuales(c(4, 1)), c(1L, 4L))
  expect_identical(cuales("2020-01-01"), 1:2)
  expect_identical(cuales(as.Date("2021-05-06")), 4L)
  expect_identical(cuales(c("lc08_b", "2021-05-06")), c(2L, 4L))
  expect_identical(cuales("LC08_B.tar.gz"), 2L)
  expect_identical(cuales("S2A_C"), 4L)
  expect_identical(cuales("descarga.zip"), 4L)
  expect_error(cuales(3), "imagen n\u00famero: 3")
  expect_error(cuales("06/05/2021"), "AAAA-MM-DD")
  expect_error(cuales("LC09_Z"), "No encontr\u00e9 la imagen: LC09_Z")
  for (malo in list(NULL, NA, c(TRUE, FALSE), 0, 1.5, "", character(0), list(1))) {
    expect_error(procesar(ruta_esc("oli"), lotes = malo), "No entend\u00ed el valor de 'lotes'")
  }
})

test_that("texto_numeros() escribe c\u00f3digo de R v\u00e1lido", {
  expect_identical(texto_numeros(3), "3")
  expect_identical(texto_numeros(c(2, 1)), "c(1, 2)")
  expect_identical(texto_numeros(1:4), "1:4")
  expect_identical(texto_numeros(c(1:3, 7, 9:10)), "c(1:3, 7, 9, 10)")
})

test_that("con lotes = FALSE y varias im\u00e1genes solo muestra la lista", {
  im <- carpeta_con("oli", "tm")
  expect_output(
    textos <- testthat::capture_messages(lista <- procesar_escenas(im, lotes = FALSE)), "LC08_L2SP_026047"
  )
  expect_true(any(grepl("no se proces\u00f3 ninguna", textos)))
  expect_identical(lista$n, 1:2)
  expect_setequal(list.files(im), c("oli", "tm"))
  una <- carpeta_con("oli")
  expect_identical(procesar(una, indices = "NDVI", lotes = FALSE)$estado$estado, "lista")
})

test_that("se detiene si se mezclan sensores y dice c\u00f3mo separarlos", {
  im <- carpeta_con("oli", "tm", "etm", "s2_511.SAFE", "s2_214.SAFE")
  expect_error(procesar(im), "Landsat 7: lotes = 2\n.*Landsat 8 y 9: lotes = 4\n.*Sentinel-2: lotes = c\\(3, 5\\)")
  expect_setequal(list.files(im), c("oli", "tm", "etm", "s2_511.SAFE", "s2_214.SAFE"))
  res <- procesar(im, indices = "NDVI", lotes = c(3, 5), combinacion = NULL)
  expect_identical(res$estado$mision, c("S2A", "S2C"))
  expect_false(dir.exists(file.path(im, "RES_COMPOSICIONES")))
})

test_that("una imagen da\u00f1ada no detiene a las dem\u00e1s y al repetir solo se hace lo que falta", {
  im <- carpeta_con("oli")
  otra_fecha(im)
  otra_fecha(im, "20230926", "oli3")
  rojo <- list.files(file.path(im, "oli2"), "SR_B4.TIF$", full.names = TRUE)
  file.rename(rojo, paste0(rojo, ".bak"))
  expect_warning(
    suppressMessages(res <- procesar_escenas(im, indices = "agua")),
    "1 de 3 im\u00e1genes no qued\u00f3 completa: 2023-09-10"
  )
  expect_identical(res$estado$estado, c("lista", "error", "lista"))
  expect_true(nzchar(res$estado$detalle[2]))
  expect_identical(res$estado$carpeta[2], "")
  expect_identical(unique(res$resumen$fecha), as.Date(c("2023-08-25", "2023-09-26")))
  antes <- archivos_de(im)

  file.rename(paste0(rojo, ".bak"), rojo)
  otra <- procesar(im, indices = "agua")
  expect_identical(otra$estado$estado, c("ya estaba", "lista", "ya estaba"))
  expect_identical(unique(otra$resumen$fecha), as.Date(c("2023-08-25", "2023-09-10", "2023-09-26")))
  comunes <- grep("bak$", names(antes), invert = TRUE, value = TRUE)
  expect_identical(archivos_de(im)[comunes], antes[comunes])
  de_una <- otra$resumen[otra$resumen$fecha != as.Date("2023-09-10"), ]
  rownames(de_una) <- NULL
  expect_equal(de_una, res$resumen)
  expect_true(all(file.exists(otra$resumen$archivo)))
})

test_that("las tablas del lote se leen y guardan rutas cortas", {
  im <- carpeta_con("oli")
  otra_fecha(im)
  res <- procesar(im, indices = c("NDVI", "FAI"), combinacion = NULL, poligono = zona_de_prueba(id = "Ca\u00f1ada, \"norte\""))
  csv <- list.files(file.path(im, "RES_INDICES"), "^lote_", full.names = TRUE)
  expect_match(basename(csv), "^lote_[0-9]{8}_[0-9]{6}_(estado|resumen)[.]csv$")
  leido <- leer_resumen(grep("resumen", csv, value = TRUE))
  expect_identical(leido$zona_imagen, rep("026047", 4))
  expect_identical(leido$zona, rep("Ca\u00f1ada, \"norte\"", 4))
  expect_equal(leido$media, res$resumen$media)
  expect_true(all(file.exists(file.path(im, "RES_INDICES", leido$archivo))))
  expect_false(any(grepl(im, readLines(csv[1], encoding = "UTF-8", warn = FALSE), fixed = TRUE)))
  repetida <- procesar(im, indices = c("NDVI", "FAI"), combinacion = NULL,
    poligono = zona_de_prueba(id = "Ca\u00f1ada, \"norte\""))
  expect_equal(repetida$resumen, res$resumen)
  expect_length(list.files(file.path(im, "RES_INDICES"), "^lote_"), 4L)
})

test_that("no da por terminado lo que se calcul\u00f3 de otra forma", {
  im <- carpeta_con("oli")
  base <- function(...) {
    fijos <- list(im, poligono = zona_de_prueba(), indices = c("NDVI", "NDWI"), combinacion = NULL)
    nuevos <- list(...)
    fijos[names(nuevos)] <- nuevos
    do.call(procesar, fijos)
  }
  base()
  antes <- archivos_de(im)
  expect_identical(base()$estado$estado, "ya estaba")
  menos <- base(indices = "NDWI")
  expect_identical(menos$estado$estado, "ya estaba")
  expect_identical(menos$resumen$indice, "NDWI")

  expect_error(base(indices = c("NDVI", "EVI")), "les falta EVI.*sobrescribir = TRUE")
  expect_error(base(indices = "FAI"), "les falta FAI")
  expect_error(base(excluir_aerosol = TRUE), "otro valor de excluir_aerosol")
  expect_error(base(buffer_interno = 1), "otro valor de buffer_interno")
  expect_error(base(min_pixeles_validos = 5, min_porcentaje_valido = 10), "min_pixeles_validos, min_porcentaje_valido")
  expect_error(base(poligono = zona_de_prueba(6)), "otro pol\u00edgono")
  expect_error(base(poligono = zona_de_prueba(id = "zona 2")), "otro pol\u00edgono")
  # Misma \u00e1rea, un p\u00edxel a la derecha
  expect_error(base(poligono = terra::shift(zona_de_prueba(), 30)), "otro pol\u00edgono")
  expect_identical(archivos_de(im), antes)

  # Sin pol\u00edgono va a otra carpeta
  expect_identical(base(poligono = NULL)$estado$estado, "lista")
  expect_identical(base(indices = "EVI", sobrescribir = TRUE)$resumen$indice, "EVI")
})

test_that("en Sentinel-2 tambi\u00e9n compara nir y las opciones de SCL", {
  im <- carpeta_con("s2_511.SAFE")
  procesar(im, indices = c("NDVI", "NDMI"), combinacion = NULL)
  expect_identical(procesar(im, indices = "NDMI", combinacion = NULL, nir = "B8A")$estado$estado, "ya estaba")
  expect_error(procesar(im, indices = "NDVI", combinacion = NULL, nir = "B8A"), "otro valor de nir")
  expect_error(
    procesar(im, indices = "NDVI", combinacion = NULL, conservar_sombras = TRUE, excluir_sin_clasificar = TRUE),
    "excluir_sin_clasificar, conservar_sombras"
  )
})

test_that("reconoce resultados a medias, sin mapas o con la tabla cambiada", {
  im <- carpeta_con("oli")
  pedir <- function(...) procesar(im, indices = "NDVI", combinacion = NULL, ...)
  destino <- dirname(pedir()$resumen$archivo)
  csv <- file.path(destino, "20230825_L8_resumen.csv")
  mapa <- file.path(destino, "20230825_L8_NDVI_30m.tif")

  # Guardado de nuevo por otro programa: sin marca, sin comillas y sin el cero de la zona
  bien <- leer_resumen(csv)
  excel <- bien
  excel$fecha <- "25/08/2023"
  excel$zona_imagen <- "26047"
  utils::write.csv(excel, csv, row.names = FALSE, na = "")
  r <- pedir()
  expect_identical(r$estado$estado, "ya estaba")
  expect_identical(r$resumen$zona_imagen, "026047")
  expect_identical(r$resumen$fecha, as.Date("2023-08-25"))

  utils::write.csv(bien[1:10], csv, row.names = FALSE)
  expect_error(pedir(), "su tabla se modific\u00f3")
  writeLines("", csv)
  expect_error(pedir(), "su tabla se modific\u00f3")
  unlink(csv)
  expect_error(pedir(), "c\u00e1lculo que no termin\u00f3.*lotes = \"LC08_L2SP_026047_20230825")
  expect_identical(pedir(sobrescribir = TRUE)$estado$estado, "lista")
  unlink(mapa)
  expect_error(pedir(), "ya no est\u00e1n todos sus mapas")
})

test_that("si solo falla la imagen de color, la escena queda incompleta y luego se completa", {
  im <- carpeta_con("oli")
  otra_fecha(im)
  azul <- list.files(file.path(im, "oli2"), "SR_B2.TIF$", full.names = TRUE)
  r0 <- terra::rast(azul) * 0
  file.rename(azul, paste0(azul, ".bak"))
  terra::writeRaster(r0, azul, datatype = "INT2U", NAflag = 0)
  res <- procesar(im, indices = "NDVI")
  expect_identical(res$estado$estado, c("lista", "incompleta"))
  expect_match(res$estado$detalle[2], "\u00edndices est\u00e1n guardados")
  expect_equal(nrow(res$resumen), 2L)

  rm(r0)
  gc()
  file.remove(azul)
  file.rename(paste0(azul, ".bak"), azul)
  otra <- procesar(im, indices = "NDVI")
  expect_identical(otra$estado$estado, c("ya estaba", "lista"))
  expect_match(otra$estado$detalle[2], "se agreg\u00f3 la imagen de color")
  # Pedir despu\u00e9s la versi\u00f3n de 8 bits tambi\u00e9n solo agrega eso
  ocho <- procesar(im, indices = "NDVI", ocho_bits = TRUE)
  expect_identical(ocho$estado$estado, c("lista", "lista"))
  expect_length(list.files(file.path(im, "RES_COMPOSICIONES"), "_8bits.tif$", recursive = TRUE), 2L)
})

test_that("no quedan temporales ni carpetas vac\u00edas tras un error o una interrupci\u00f3n", {
  im <- carpeta_con("oli")
  salida <- file.path(im, "RES_nueva", "sub")
  antes <- ls(.registro_carpetas_temporales, all.names = TRUE)
  local({
    testthat::local_mocked_bindings(guardar_resultados_escena = function(...) stop("disco lleno"))
    expect_error(procesar(im, indices = "NDVI", carpeta_salida = salida), "Detalle t\u00e9cnico: disco lleno")
  })
  expect_false(dir.exists(salida))

  local({
    vistos <- NULL
    testthat::local_mocked_bindings(guardar_resultados_escena = function(...) {
      vistos <<- list.files(file.path(im, "RES_INDICES"), "^t_[0-9a-f]{4}$")
      interrumpir()
    })
    fin <- tryCatch(procesar(im, indices = "NDVI"), interrupt = function(e) "cortado")
    expect_identical(fin, "cortado")
    expect_length(vistos, 1L)
  })
  expect_setequal(list.files(im), c("oli", "RES_nueva"))
  expect_identical(ls(.registro_carpetas_temporales, all.names = TRUE), antes)

  procesar(im, indices = "NDVI")
  expect_length(list.files(file.path(im, "RES_INDICES"), "^t_", recursive = TRUE, include.dirs = TRUE), 0L)
})

test_that("con una sola imagen no repite los avisos ni el motivo de la falla", {
  im <- carpeta_con("oli")
  textos <- function(expr) {
    juntos <- character(0)
    tryCatch(
      withCallingHandlers(expr, message = function(m) {
        juntos <<- c(juntos, conditionMessage(m))
        invokeRestart("muffleMessage")
      }, warning = function(w) {
        juntos <<- c(juntos, conditionMessage(w))
        invokeRestart("muffleWarning")
      }),
      error = function(e) juntos <<- c(juntos, conditionMessage(e))
    )
    juntos
  }
  testthat::local_mocked_bindings(calcular_y_guardar = function(...) avisar("ojo con esto"))
  expect_equal(sum(grepl("ojo con esto", textos(procesar_escenas(im, indices = "NDVI", combinacion = NULL)))), 1L)
  testthat::local_mocked_bindings(calcular_y_guardar = function(...) detener("no se pudo"))
  expect_equal(sum(grepl("no se pudo", textos(procesar_escenas(im, indices = "NDVI")), ignore.case = TRUE)), 1L)
})

test_that("al interrumpir un lote dice c\u00f3mo seguir", {
  im <- carpeta_con("oli")
  otra_fecha(im)
  original <- calcular_y_guardar
  local({
    veces <- 0L
    testthat::local_mocked_bindings(calcular_y_guardar = function(...) {
      veces <<- veces + 1L
      if (veces == 2L) interrumpir()
      original(...)
    })
    textos <- character(0)
    withCallingHandlers(
      tryCatch(procesar_escenas(im, indices = "NDVI"), interrupt = function(e) NULL),
      message = function(m) {
        textos <<- c(textos, conditionMessage(m))
        invokeRestart("muffleMessage")
      }, warning = function(w) invokeRestart("muffleWarning")
    )
    expect_true(any(grepl("Se interrumpi\u00f3. Repite la misma instrucci\u00f3n", textos)))
  })
  expect_identical(procesar(im, indices = "NDVI")$estado$estado, c("ya estaba", "lista"))
})

test_that("informa de los restos de una sesi\u00f3n que se cerr\u00f3 de golpe", {
  im <- carpeta_con("oli")
  dir.create(file.path(im, "RES_INDICES", "t_ab12"), recursive = TRUE)
  file.create(file.path(im, "RES_INDICES", "t_ab12", "resp_ind_30m_x.tif"))
  dentro <- file.path(im, "RES_INDICES", "20230825_L8_026047", "t_cd34")
  dir.create(dentro, recursive = TRUE)
  file.create(file.path(dentro, c("20230825_L8_NDVI_30m.tif", ".p_1a2b20230825_L8_NDWI_30m.tif")))
  textos <- testthat::capture_messages(suppressWarnings(procesar_escenas(im, indices = "NDVI", combinacion = NULL)))
  expect_length(grep("temporales de otra sesi\u00f3n de R: t_ab12", textos), 1L)
  expect_length(grep("temporales de otra sesi\u00f3n de R: t_cd34", textos), 1L)
  expect_true(all(dir.exists(c(file.path(im, "RES_INDICES", "t_ab12"), dentro))))
})

test_that("dos im\u00e1genes con la misma fecha, misi\u00f3n y zona no se pisan", {
  im <- carpeta_con("oli")
  otra_fecha(im, "20230825", "gemela")
  mtl <- list.files(file.path(im, "gemela"), "_MTL.txt$", full.names = TRUE)
  txt <- readLines(mtl, warn = FALSE)
  writeLines(gsub("20230902", "20230903", txt), mtl)
  res <- procesar(im, indices = "NDVI")
  expect_identical(res$estado$estado, c("lista", "error"))
  expect_match(res$estado$detalle[2], "misma fecha, misi\u00f3n y zona")
  expect_error(procesar(im, indices = "NDVI", lotes = 2), "son de otra imagen con la misma fecha")
})

test_that("cada imagen guarda junto a su carpeta y las tablas van en la carpeta pedida", {
  im <- carpeta_con()
  for (sub in c("a", "b")) dir.create(file.path(im, sub))
  file.copy(ruta_esc("oli"), file.path(im, "a"), recursive = TRUE)
  otra_fecha(file.path(im, "b"))
  res <- procesar(im, indices = "NDVI", combinacion = NULL)
  expect_match(res$resumen$archivo[1], "/a/RES_INDICES/")
  expect_match(res$resumen$archivo[2], "/b/RES_INDICES/")
  expect_length(list.files(file.path(im, "RES_INDICES"), "^lote_"), 2L)
})

test_that("valida todo antes de abrir las im\u00e1genes", {
  im <- carpeta_con("oli")
  expect_error(procesar(im, indices = "NDVX"), "NDVX")
  expect_error(procesar(im, combinacion = "raro"), "raro")
  for (n in list(0, 1.5, NA, "2", c(1, 2), Inf)) expect_error(procesar(im, nucleos = n), "'nucleos'")
  expect_error(procesar(im, sobrescribir = NA), "'sobrescribir'")
  expect_error(procesar(im, ocho_bits = "si"), "'ocho_bits'")
  expect_error(procesar(im, buffer = 1), "no conoce el argumento 'buffer'")
  expect_error(procesar(im, "a", "b", "c", 1, 1, NULL, FALSE, 5), "sin nombre")
  expect_error(procesar(im, buffer_interno = -1), "buffer_interno")
  expect_error(procesar(im, carpeta_salida = 3), "carpeta_salida")
  expect_error(procesar(im, indices = c("NDRE", "NDCI")), "solo existe.*Sentinel-2")
  expect_error(procesar(file.path(im, "nada")), "No encontr\u00e9")
  expect_error(procesar(im, carpeta_salida = file.path(im, strrep("x", 200))), "240 caracteres")
  expect_setequal(list.files(im), "oli")
})

test_that("acepta la tabla filtrada de buscar_escenas() con sus n\u00fameros", {
  im <- carpeta_con("oli", "tm")
  tabla <- suppressMessages(buscar_escenas(im, fecha_inicio = "2020-01-01"))
  expect_identical(tabla$n, 2L)
  res <- procesar(tabla, indices = "NDVI", lotes = 2)
  expect_identical(res$estado$n, 2L)
  expect_identical(res$estado$mision, "L8")
})

test_that("con dos n\u00facleos el resultado es el mismo", {
  skip_on_cran()
  skip_if(
    exists(".__DEVTOOLS__", envir = asNamespace("Respectrales"), inherits = FALSE),
    "necesita el paquete instalado"
  )
  im <- carpeta_con("oli")
  otra_fecha(im)
  otra_fecha(im, "20230926", "oli3")
  file.remove(list.files(file.path(im, "oli2"), "SR_B4.TIF$", full.names = TRUE))
  z <- zona_de_prueba(id = "Ca\u00f1ada")
  uno <- procesar(im, z, "vegetacion", carpeta_salida = file.path(im, "RES_1"))
  textos <- testthat::capture_messages(
    dos <- suppressWarnings(procesar_escenas(im, z, "vegetacion", carpeta_salida = file.path(im, "RES_2"), nucleos = 2))
  )
  expect_true(any(grepl("Procesando al mismo tiempo 2 de 3", textos)))
  expect_false(any(grepl("Sigo con una imagen", textos)))
  expect_identical(dos$estado$estado, c("lista", "error", "lista"))
  expect_identical(dos$estado[c("detalle", "avisos")], uno$estado[c("detalle", "avisos")])
  dos$resumen$archivo <- sub("RES_2", "RES_1", dos$resumen$archivo, fixed = TRUE)
  expect_equal(dos$resumen, uno$resumen)
  a <- archivos_de(file.path(im, "RES_1"))
  b <- archivos_de(file.path(im, "RES_2"))
  a <- a[!grepl("aux[.]xml$", names(a))]
  expect_identical(b[names(a)], a)
  expect_length(list.files(file.path(im, "RES_2", "RES_INDICES"), "^t_"), 0L)
})

test_that("si no se pueden abrir m\u00e1s procesos o uno se cierra, sigue adelante", {
  im <- carpeta_con("oli")
  otra_fecha(im)
  otra_fecha(im, "20230926", "oli3")
  local({
    testthat::local_mocked_bindings(abrir_nucleos = function(n) NULL)
    expect_identical(
      procesar(im, indices = "NDVI", nucleos = 2, carpeta_salida = file.path(im, "RES_1"))$estado$estado,
      rep("lista", 3)
    )
  })
  local({
    # Un objeto que no es un cluster hace fallar a clusterApply(), como un proceso ca\u00eddo
    testthat::local_mocked_bindings(abrir_nucleos = function(n) structure(list(1, 2), class = "cluster"))
    res <- procesar(im, indices = "NDVI", nucleos = 2, carpeta_salida = file.path(im, "RES_2"))
    expect_identical(res$estado$estado, c("error", "error", "lista"))
    expect_match(res$estado$detalle[1], "nucleos = 1")
  })
})

test_that("no usa varios n\u00facleos si abrir\u00edan otra copia del paquete", {
  skip_on_cran()
  testthat::local_mocked_bindings(carpeta_del_paquete = function() "/otra/copia")
  textos <- testthat::capture_messages(cluster <- abrir_nucleos(2))
  expect_null(cluster)
  expect_match(textos, "Sigo con una imagen a la vez", all = FALSE)
})
