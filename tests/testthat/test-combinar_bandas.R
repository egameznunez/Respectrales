ruta_esc <- function(...) testthat::test_path("fixtures", "esc", ...)

copiar_escena <- function(nombre, destino_padre, nuevo = nombre) {
  dest <- file.path(destino_padre, nuevo)
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  file.copy(list.files(ruta_esc(nombre), full.names = TRUE), dest, recursive = TRUE)
  dest
}

carpeta_prueba <- function(patron = "comb_") {
  d <- tempfile(patron)
  dir.create(d, recursive = TRUE)
  gsub("\\\\", "/", d)
}

# Escribe valores DN en una banda conservando su geometria. `sin_nodata` deja el
# archivo sin NoData en el encabezado, como los .jp2 reales
poner_dn <- function(ruta, dn) {
  r <- terra::rast(ruta) * 1
  terra::values(r) <- rep_len(dn, terra::ncell(r))
  f <- paste0(ruta, ".tmp.tif")
  terra::writeRaster(r, f, overwrite = TRUE,
    wopt = list(datatype = "INT2U", gdal = "COMPRESS=DEFLATE", progress = 0))
  unlink(ruta)
  file.rename(f, ruta)
  invisible(ruta)
}

# Llena todas las bandas de reflectancia con numeros distintos en cada archivo
variar_bandas <- function(dir_esc, semilla = 1) {
  f <- list.files(dir_esc, "(_SR_B[0-9]\\.TIF|_B[0-9A]+_[12]0m\\.tif)$", recursive = TRUE, full.names = TRUE)
  set.seed(semilla)
  for (x in f) {
    poner_dn(x, sample(7000:40000, terra::ncell(terra::rast(x)), replace = TRUE))
  }
  invisible(f)
}

banda <- function(dir_esc, patron) {
  list.files(dir_esc, patron, recursive = TRUE, full.names = TRUE)[1L]
}

callado <- function(expr) suppressMessages(expr)

poligono_rect <- function(xmin, xmax, ymin, ymax, crs = "EPSG:32614") {
  v <- terra::as.polygons(terra::ext(xmin, xmax, ymin, ymax), crs = crs)
  v$id_unidad <- "zona_total"
  v
}

leer_xml_plano <- function(ruta) paste(readLines(ruta, encoding = "UTF-8", warn = FALSE), collapse = "\n")
extraer <- function(txt, etiqueta) {
  m <- regmatches(txt, gregexpr(paste0("(?<=<", etiqueta, ">)[^<]+"), txt, perl = TRUE))[[1L]]
  as.numeric(m)
}

test_that("percentiles y 8 bits coinciden con las cuentas hechas a mano", {
  # DN 1000..5000, escala 0.0001 y suma -0.1: reflectancias 0, 0.1, 0.2, 0.3, 0.4
  conteo <- tabulate(c(1000, 2000, 3000, 4000, 5000), 65535)
  lim <- percentil_desde_conteo(conteo, c(0.02, 0.98), 0.0001, -0.1)
  expect_equal(lim, c(0.008, 0.392), tolerance = 1e-12)

  v <- matrix(rep(c(0, 0.1, 0.3, 0.4), 3), ncol = 3)
  esperado <- matrix(rep(c(1, 62, 194, 255), 3), ncol = 3)
  expect_equal(estirar_ocho_bits(v, rep(0.008, 3), rep(0.392, 3)), esperado)
})

test_that("los percentiles son iguales a quantile(type = 7), tambien con un solo pixel", {
  set.seed(7)
  for (n in c(1, 2, 3, 49, 50, 51, 1000)) {
    dn <- sample(c(1, 900:1100, 65535), n, replace = TRUE)
    refl <- dn * 0.0000275 - 0.2
    expect_equal(
      percentil_desde_conteo(tabulate(dn, 65535), c(0.02, 0.98), 0.0000275, -0.2),
      unname(stats::quantile(refl, c(0.02, 0.98), type = 7)),
      tolerance = 1e-12
    )
  }
})

test_that("las cinco combinaciones usan las bandas correctas en cada sensor", {
  tmp <- carpeta_prueba()
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)
  # Numero de banda en orden rojo, verde y azul, segun el resumen
  oli <- list(color_verdadero = c(4, 3, 2), infrarrojo = c(5, 4, 3), urbano = c(7, 6, 4),
    vegetacion_ciudad = c(6, 5, 2), incendios = c(7, 5, 4))
  tm <- list(color_verdadero = c(3, 2, 1), infrarrojo = c(4, 3, 2), urbano = c(7, 5, 3),
    vegetacion_ciudad = c(5, 4, 1), incendios = c(7, 4, 3))

  for (s in c("oli", "tm", "etm")) {
    d <- copiar_escena(s, tmp)
    variar_bandas(d)
    esc <- callado(leer_escenas(d))
    res <- callado(combinar_bandas(esc, guardar = FALSE))[[1L]]
    tabla <- if (s == "oli") oli else tm
    expect_identical(names(res$reflectancia), names(tabla))
    for (n in names(tabla)) {
      for (k in 1:3) {
        dn <- terra::values(terra::rast(banda(d, paste0("_SR_B", tabla[[n]][k], "\\.TIF$"))))[, 1L]
        expect_equal(
          unname(terra::values(res$reflectancia[[n]])[, k]), dn * 0.0000275 - 0.2,
          tolerance = 1e-6, info = paste(s, n, k)
        )
      }
    }
  }

  s2 <- list(color_verdadero = c("B04_10m", "B03_10m", "B02_10m"), infrarrojo = c("B08_10m", "B04_10m", "B03_10m"),
    urbano = c("B12_20m", "B11_20m", "B04_20m"), vegetacion_ciudad = c("B11_20m", "B8A_20m", "B02_20m"),
    incendios = c("B12_20m", "B8A_20m", "B04_20m"))
  d <- copiar_escena("s2_511.SAFE", tmp)
  variar_bandas(d)
  esc <- callado(leer_escenas(d))
  res <- callado(combinar_bandas(esc, guardar = FALSE))[[1L]]
  mb <- esc[[1L]]$meta$bandas
  for (n in names(s2)) {
    r <- res$reflectancia[[n]]
    expect_equal(terra::res(r)[1L], if (grepl("10m", s2[[n]][1L])) 10 else 20)
    for (k in 1:3) {
      dn <- terra::values(terra::rast(banda(d, paste0("_", s2[[n]][k], "\\.tif$"))))[, 1L]
      fila <- mb[mb$codigo == sub("_.*", "", s2[[n]][k]) & mb$resolucion == terra::res(r)[1L], ]
      expect_equal(unname(terra::values(r)[, k]), dn * fila$escala + fila$suma, tolerance = 1e-6, info = paste(n, k))
    }
  }
  expect_identical(names(res$reflectancia$incendios), c("swir2_B12", "nir_estrecho_B8A", "rojo_B04"))
})

test_that("resolver_combinacion distingue combinaciones, bandas propias y errores", {
  expect_identical(names(resolver_combinacion("todas")), names(catalogo_combinaciones()))
  tres <- resolver_combinacion(c("Color_Verdadero", "URBANO", "incendios"))
  expect_identical(names(tres), c("color_verdadero", "urbano", "incendios"))
  expect_false(attr(tres, "propia"))
  expect_identical(names(resolver_combinacion(c("urbano", "urbano"))), "urbano")

  propia <- resolver_combinacion(c("SWIR1", "nir", "rojo"))
  expect_identical(names(propia), "swir1_nir_rojo")
  expect_true(attr(propia, "propia"))
  igual <- resolver_combinacion(c("nir", "rojo", "verde"))
  expect_identical(names(igual), "infrarrojo")

  expect_error(resolver_combinacion(c("nir", "rojo")), "tres bandas y se indicaron 2")
  expect_error(resolver_combinacion(c("nir", "rojo", "rojo")), "distintas")
  expect_error(resolver_combinacion(c("nir", "rojo", "urbano")), "mezclaste")
  expect_error(resolver_combinacion(c("nir", "rojo", "termica")), "termica.*color_verdadero")
  expect_error(resolver_combinacion(5), "debe ser texto")
  expect_error(resolver_combinacion(character(0)), "debe ser texto")
  expect_error(resolver_combinacion(NA_character_), "debe ser texto")
})

test_that("bandas propias en Sentinel-2 y Landsat", {
  s2 <- callado(leer_escenas(ruta_esc("s2_511.SAFE")))
  oli <- callado(leer_escenas(ruta_esc("oli")))
  correr <- function(e, b) suppressWarnings(callado(combinar_bandas(e, b, guardar = FALSE)))[[1L]]

  a10 <- correr(s2, c("azul", "nir", "rojo"))$reflectancia[[1L]]
  expect_identical(names(a10), c("azul_B02", "nir_B08", "rojo_B04"))
  expect_equal(terra::res(a10), c(10, 10))

  msgs <- capture_messages(suppressWarnings(combinar_bandas(s2, c("swir1", "nir", "verde"), guardar = FALSE)))
  expect_length(grep("'nir' \\(B08\\) se cambia por 'nir_estrecho'", msgs), 1L)
  a20 <- correr(s2, c("swir1", "nir", "verde"))$reflectancia
  expect_identical(names(a20), "swir1_nir_verde")
  expect_identical(names(a20[[1L]]), c("swir1_B11", "nir_estrecho_B8A", "verde_B03"))
  expect_equal(terra::res(a20[[1L]]), c(20, 20))

  expect_error(correr(s2, c("nir", "nir_estrecho", "rojo")), "no se pueden juntar")
  expect_error(correr(oli, c("borde_rojo", "rojo", "verde")), "solo existe en Sentinel-2")
  expect_identical(names(correr(oli, c("swir1", "nir", "rojo"))$reflectancia[[1L]]), c("swir1_B6", "nir_B5", "rojo_B4"))
})

test_that("conserva extremos, nube y saturacion; un pixel incompleto queda sin dato en las tres bandas", {
  tmp <- carpeta_prueba()
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)
  d <- copiar_escena("oli", tmp)
  variar_bandas(d)
  rojo <- terra::values(terra::rast(banda(d, "_SR_B4\\.TIF$")))[, 1L]
  rojo[1:3] <- c(5000, 60000, 0) # -0.0625, 1.45 y sin dato
  poner_dn(banda(d, "_SR_B4\\.TIF$"), rojo)
  poner_dn(banda(d, "_QA_PIXEL\\.TIF$"), 8L)     # todo nube
  poner_dn(banda(d, "_QA_RADSAT\\.TIF$"), 8L)    # todo saturado en rojo

  esc <- callado(leer_escenas(d))
  res <- callado(combinar_bandas(esc, "color_verdadero", ocho_bits = TRUE, guardar = FALSE))[[1L]]
  v <- terra::values(res$reflectancia[[1L]])
  expect_equal(unname(v[1:2, 1L]), c(-0.0625, 1.45), tolerance = 1e-6)
  expect_true(all(is.na(v[3L, ])))
  expect_identical(sum(is.na(v[, 2L])), 1L)
  expect_identical(unique(res$limites$pixeles), 1599)

  original <- terra::values(esc[[1L]]$refl$r30[[c("rojo", "verde", "azul")]])[-3L, ]
  q <- apply(original, 2L, stats::quantile, probs = c(0.02, 0.98), type = 7)
  expect_equal(res$limites$p2, unname(q[1L, ]), tolerance = 1e-12)
  expect_equal(res$limites$p98, unname(q[2L, ]), tolerance = 1e-12)

  b <- terra::values(res$ocho_bits[[1L]])
  expect_true(all(is.na(b[3L, ])))
  expect_equal(range(b, na.rm = TRUE), c(1, 255))
  esperado <- 1 + round(254 * pmin(1, pmax(0, (original[, 2L] - q[1L, 2L]) / (q[2L, 2L] - q[1L, 2L]))))
  expect_equal(unname(b[-3L, 2L]), unname(esperado))
})

test_that("con poligono solo cuenta y conserva lo que esta dentro, sin importar el tamano del bloque", {
  tmp <- carpeta_prueba()
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)
  d <- copiar_escena("oli", tmp)
  variar_bandas(d)
  tri <- terra::vect("POLYGON ((500100 2100100, 501000 2100100, 500100 2101000, 500100 2100100))", crs = "EPSG:32614")
  tri$id_unidad <- "zona_total"
  esc <- callado(leer_escenas(d, tri))
  a <- callado(ejecutar_combinar_bandas(esc, "infrarrojo", ocho_bits = TRUE, guardar = FALSE))[[1L]]
  b <- callado(ejecutar_combinar_bandas(esc, "infrarrojo", ocho_bits = TRUE, guardar = FALSE, filas_bloque = 7L))[[1L]]
  r <- a$reflectancia$infrarrojo

  xy <- terra::xyFromCell(r, seq_len(terra::ncell(r)))
  dentro <- xy[, 1L] > 500100 & xy[, 2L] > 2100100 & (xy[, 1L] + xy[, 2L]) < 2601100
  expect_identical(unname(!is.na(terra::values(r)[, 1L])), dentro)
  original <- terra::values(esc[[1L]]$refl$r30$nir)[dentro, 1L]
  expect_equal(a$limites$p98[1L], unname(stats::quantile(original, 0.98)), tolerance = 1e-12)

  expect_identical(terra::values(r), terra::values(b$reflectancia$infrarrojo))
  expect_identical(terra::values(a$ocho_bits$infrarrojo), terra::values(b$ocho_bits$infrarrojo))
  expect_identical(a$limites, b$limites)
})

test_that("banda sin contraste y combinacion sin pixeles validos", {
  tmp <- carpeta_prueba()
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)
  d <- copiar_escena("oli", tmp)
  variar_bandas(d)
  poner_dn(banda(d, "_SR_B4\\.TIF$"), 12000L)
  poner_dn(banda(d, "_SR_B7\\.TIF$"), 0L)
  esc <- callado(leer_escenas(d))
  sal <- file.path(tmp, "sal")

  expect_warning(
    res <- callado(combinar_bandas(esc, "color_verdadero", ocho_bits = TRUE, carpeta_salida = sal)),
    "sin contraste: rojo\\."
  )
  expect_equal(unique(terra::values(res[[1L]]$ocho_bits[[1L]])[, 1L]), 128)
  txt <- leer_xml_plano(res[[1L]]$archivos$ruta[res[[1L]]$archivos$tipo == "estilo"])
  expect_equal(extraer(txt, "maxValue")[1L] - extraer(txt, "minValue")[1L], 0.0001, tolerance = 1e-6)

  avisos <- capture_warnings(res2 <- callado(combinar_bandas(esc, c("urbano", "infrarrojo"), carpeta_salida = sal)))
  expect_true(any(grepl("urbano.*ning\u00fan p\u00edxel con dato", avisos)))
  expect_identical(names(res2[[1L]]$reflectancia), "infrarrojo")
  expect_length(list.files(sal, "urbano|^\\.p_", recursive = TRUE, all.files = TRUE), 0L)
  expect_error(callado(combinar_bandas(esc, "urbano", carpeta_salida = sal)), "ning\u00fan p\u00edxel con dato")
})

test_that("archivos: nombres, tipo de dato, sin dato, colores y estilo", {
  tmp <- carpeta_prueba("comb \u00e1cento \u00f1 ")
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)
  d <- copiar_escena("oli", tmp)
  variar_bandas(d)
  esc <- callado(leer_escenas(d))
  previo <- options(OutDec = ",")
  on.exit(options(previo), add = TRUE)
  res <- callado(combinar_bandas(esc, "infrarrojo", ocho_bits = TRUE, carpeta_salida = tmp))[[1L]]
  options(previo)

  base <- file.path(tmp, "RES_COMPOSICIONES", "20230825_L8_026047")
  expect_setequal(
    list.files(base, all.files = TRUE, no.. = TRUE),
    c("20230825_L8_infrarrojo_30m.tif", "20230825_L8_infrarrojo_30m.qml", "20230825_L8_infrarrojo_30m_8bits.tif")
  )
  expect_identical(res$archivos$tipo, c("reflectancia", "estilo", "ocho_bits"))
  expect_true(all(res$archivos$nuevo))
  expect_true(all(file.exists(res$archivos$ruta)))

  for (r in list(res$reflectancia$infrarrojo, res$ocho_bits$infrarrojo)) {
    expect_identical(names(r), c("nir_B5", "rojo_B4", "verde_B3"))
    expect_true(terra::has.RGB(r))
    expect_false(any(terra::inMemory(r)))
  }
  expect_identical(terra::datatype(res$reflectancia$infrarrojo), rep("FLT4S", 3))
  expect_identical(terra::datatype(res$ocho_bits$infrarrojo), rep("INT1U", 3))
  info <- terra::describe(res$archivos$ruta[1L])
  expect_true(any(grepl("NoData Value=-9999", info)))
  info8 <- terra::describe(res$archivos$ruta[3L])
  expect_true(any(grepl("NoData Value=0", info8)))

  txt <- leer_xml_plano(res$archivos$ruta[2L])
  expect_equal(extraer(txt, "minValue"), res$limites$p2, tolerance = 1e-7)
  expect_equal(extraer(txt, "maxValue"), res$limites$p98, tolerance = 1e-7)
  expect_false(grepl("[0-9],[0-9]", txt))
  abiertas <- regmatches(txt, gregexpr("<([A-Za-z]+)(?=[^>]*[^/]>|>)", txt, perl = TRUE))[[1L]]
  cerradas <- regmatches(txt, gregexpr("</[A-Za-z]+", txt))[[1L]]
  expect_setequal(sub("<", "", abiertas), sub("</", "", cerradas))
  expect_length(abiertas, length(cerradas))

  tabla <- callado(buscar_escenas(tmp))
  expect_identical(nrow(tabla), 1L)
})

test_that("sobrescribir respeta o reemplaza los archivos existentes", {
  tmp <- carpeta_prueba()
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)
  d <- copiar_escena("oli", tmp)
  variar_bandas(d)
  esc <- callado(leer_escenas(d))
  sal <- file.path(tmp, "sal")
  r1 <- callado(combinar_bandas(esc, "infrarrojo", carpeta_salida = sal))[[1L]]
  md5 <- tools::md5sum(r1$archivos$ruta)

  avisos <- capture_warnings(r2 <- callado(combinar_bandas(esc, "infrarrojo", carpeta_salida = sal))[[1L]])
  expect_match(avisos, "ya existe y no se sobrescribi\u00f3", all = TRUE)
  expect_identical(tools::md5sum(r1$archivos$ruta), md5)
  expect_false(any(r2$archivos$nuevo))
  expect_identical(nrow(r2$limites), 0L)
  expect_identical(names(r2$reflectancia), "infrarrojo")

  # Reflectancia existente y 8 bits nuevos
  r3 <- suppressWarnings(callado(combinar_bandas(esc, "infrarrojo", ocho_bits = TRUE, carpeta_salida = sal)))[[1L]]
  expect_identical(r3$archivos$nuevo[r3$archivos$tipo == "ocho_bits"], TRUE)
  expect_identical(r3$archivos$nuevo[r3$archivos$tipo == "reflectancia"], FALSE)
  expect_equal(r3$limites, r1$limites)
  expect_identical(tools::md5sum(r1$archivos$ruta), md5)

  # Otra zona en la misma carpeta: no se usa ni se cambia
  pol <- poligono_rect(500100, 500700, 2100100, 2100700)
  esc_pol <- callado(leer_escenas(d, pol))
  esc_pol[[1L]]$meta$sufijo <- ""
  avisos <- capture_warnings(
    expect_error(callado(combinar_bandas(esc_pol, "infrarrojo", carpeta_salida = sal)), "No qued\u00f3 ninguna")
  )
  expect_match(avisos, "otra zona o de otras bandas", all = TRUE)
  expect_identical(tools::md5sum(r1$archivos$ruta), md5)

  # TRUE reemplaza, borra las estadisticas viejas y avisa de los 8 bits anteriores
  aux <- paste0(r1$archivos$ruta[1L], ".aux.xml")
  writeLines("<PAMDataset/>", aux)
  avisos <- capture_warnings(
    r4 <- callado(combinar_bandas(esc_pol, "infrarrojo", carpeta_salida = sal, sobrescribir = TRUE))[[1L]]
  )
  expect_match(avisos, "versi\u00f3n anterior de 8 bits", all = TRUE)
  expect_false(file.exists(aux))
  expect_false(any(tools::md5sum(r1$archivos$ruta) == md5))
  expect_identical(dim(r4$reflectancia$infrarrojo), dim(esc_pol[[1L]]$refl$r30[[1:3]]))

  # Un estilo suelto del usuario tampoco se toca
  unlink(r1$archivos$ruta[1L])
  writeLines("mio", r1$archivos$ruta[2L])
  expect_warning(callado(combinar_bandas(esc, "infrarrojo", carpeta_salida = sal)), "El estilo ya existe")
  expect_identical(readLines(r1$archivos$ruta[2L]), "mio")
})

test_that("si falla a la mitad no quedan restos y el archivo anterior sigue intacto", {
  tmp <- carpeta_prueba()
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)
  d <- copiar_escena("oli", tmp)
  variar_bandas(d)
  pol <- poligono_rect(500100, 500700, 2100100, 2100700)
  esc <- callado(leer_escenas(d, pol))
  sal <- file.path(tmp, "sal")
  r1 <- callado(combinar_bandas(esc, "infrarrojo", carpeta_salida = sal))[[1L]]
  md5 <- tools::md5sum(r1$archivos$ruta)
  masc <- function() list.files(tempdir(), "^masc_r|^comp_")
  antes <- masc()

  local({
    local_mocked_bindings(percentil_desde_conteo = function(...) stop("falla"))
    expect_error(
      callado(combinar_bandas(esc, "infrarrojo", carpeta_salida = sal, sobrescribir = TRUE)),
      "espacio libre"
    )
    expect_error(callado(combinar_bandas(esc, "infrarrojo", guardar = FALSE)), "espacio libre")
  })
  expect_identical(tools::md5sum(r1$archivos$ruta), md5)
  expect_length(list.files(sal, "^\\.p_", recursive = TRUE, all.files = TRUE), 0L)
  expect_identical(masc(), antes)
})

test_that("guardar = FALSE da los mismos valores y no escribe junto a la escena", {
  tmp <- carpeta_prueba()
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)
  d <- copiar_escena("tm", tmp)
  variar_bandas(d)
  esc <- callado(leer_escenas(d))
  antes <- tools::md5sum(list.files(tmp, recursive = TRUE, full.names = TRUE, all.files = TRUE))
  temporal <- callado(combinar_bandas(esc, "urbano", guardar = FALSE))[[1L]]
  expect_identical(tools::md5sum(list.files(tmp, recursive = TRUE, full.names = TRUE, all.files = TRUE)), antes)
  msgs <- capture_messages(
    combinar_bandas(esc, "urbano", guardar = FALSE, carpeta_salida = tmp, sobrescribir = TRUE)
  )
  expect_length(grep("no tienen efecto 'carpeta_salida' ni 'sobrescribir'", msgs), 1L)

  # Por defecto guarda junto a la escena, sin cambiar las imagenes de entrada
  guardado <- callado(combinar_bandas(esc, "urbano"))[[1L]]
  expect_true(dir.exists(file.path(tmp, "RES_COMPOSICIONES")))
  expect_identical(tools::md5sum(names(antes)), antes)
  expect_identical(terra::values(temporal$reflectancia$urbano), terra::values(guardado$reflectancia$urbano))
})

test_that("varias escenas, subconjuntos, escena danada, repetida e impresion", {
  tmp <- carpeta_prueba()
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)
  dirs <- vapply(c("oli", "tm", "s2_511.SAFE"), copiar_escena, character(1), destino_padre = tmp)
  lapply(dirs, variar_bandas)
  esc <- callado(leer_escenas(unname(dirs)))
  sal <- file.path(tmp, "sal")

  msgs <- capture_messages(res <- combinar_bandas(esc, "color_verdadero", carpeta_salida = sal))
  expect_s3_class(res, "composiciones")
  expect_identical(names(res), names(esc))
  expect_true(any(grepl("Combinando 2 de 3 \\(67 %\\)", msgs)))
  expect_true(any(grepl("color_verdadero a 10 m: 100 %", msgs)))
  # En imágenes chicas solo se avisa al terminar cada una
  expect_false(any(grepl(" m: [1-9]0 %", msgs)))
  expect_true(any(grepl("cerca de 1 GB", msgs)))

  txt <- capture.output(print(res))
  expect_match(txt[1L], "3 escenas con im\u00e1genes de color")
  expect_true(any(grepl("color_verdadero \\(10 m\\)", txt)))
  expect_true(any(grepl("plotRGB\\(res\\[\\[1\\]\\]\\$reflectancia\\$color_verdadero", txt)))
  expect_s3_class(res[1L], "composiciones")
  expect_length(res[1:2], 2L)

  una <- callado(combinar_bandas(esc[1L], "urbano", guardar = FALSE))
  dos <- callado(combinar_bandas(esc[[1L]], "urbano", guardar = FALSE))
  expect_identical(terra::values(una[[1L]]$reflectancia$urbano), terra::values(dos[[1L]]$reflectancia$urbano))

  # Dos escenas con la misma fecha, mision y zona no se pisan
  gemela <- esc[c(1L, 1L)]
  gemela[[2L]]$meta$escena <- "otra"
  names(gemela)[2L] <- "otra"
  expect_warning(
    r <- callado(combinar_bandas(gemela, "urbano", carpeta_salida = file.path(tmp, "g"))),
    "misma fecha, misi\u00f3n y zona"
  )
  expect_length(r, 1L)
  # Tampoco cuando la carpeta de salida aun no existe y su ruta es relativa
  anterior <- setwd(tmp)
  on.exit(setwd(anterior), add = TRUE, after = FALSE)
  expect_warning(
    r <- callado(combinar_bandas(gemela, "urbano", carpeta_salida = "relativa")),
    "misma fecha, misi\u00f3n y zona"
  )
  expect_length(r, 1L)
  setwd(anterior)
  msgs <- capture_messages(r <- combinar_bandas(esc[c(1L, 1L)], "urbano", guardar = FALSE))
  expect_length(grep("viene repetida", msgs), 1L)
  expect_length(r, 1L)

  # Una escena movida entre dos: avisa y sigue
  file.rename(dirs[["tm"]], paste0(dirs[["tm"]], "_movida"))
  expect_warning(
    r <- callado(combinar_bandas(esc, "urbano", guardar = FALSE)), "se movi\u00f3 o se borr\u00f3"
  )
  expect_length(r, 2L)
  expect_false(any(grepl("^LT05", names(r))))
  expect_error(callado(combinar_bandas(esc[grepl("^LT05", names(esc))], "urbano", guardar = FALSE)), "se movi\u00f3 o se borr\u00f3")
})

test_that("errores claros", {
  esc <- callado(leer_escenas(ruta_esc("oli")))
  msg <- tryCatch(combinar_bandas(), error = conditionMessage)
  expect_match(msg, "Falta indicar 'escenas'")
  expect_match(msg, "Estructura: combinar_bandas(escenas, combinacion = \"todas\"", fixed = TRUE)
  expect_match(msg, "\\?combinar_bandas")

  expect_error(combinar_bandas("no_existe.tar"), "No encontr\u00e9 el archivo o carpeta: no_existe.tar")
  expect_error(combinar_bandas(""), "rutas vac\u00edas")
  pol <- poligono_rect(500100, 500700, 2100100, 2100700)
  expect_error(combinar_bandas(esc, "urbano", poligono = pol), "indica el pol\u00edgono en leer_escenas\\(\\)")
  tabla <- callado(buscar_escenas(ruta_esc("oli")))
  expect_error(combinar_bandas(tabla), "Pasaste una tabla.*combinar_bandas\\(\\)")
  expect_error(combinar_bandas(esc, ocho_bits = NA), "'ocho_bits' debe ser TRUE o FALSE")
  expect_error(combinar_bandas(esc, sobrescribir = "si"), "'sobrescribir' debe ser TRUE o FALSE")
  expect_error(combinar_bandas(esc, guardar = 1), "'guardar'")
  expect_error(
    callado(combinar_bandas(esc, "urbano", carpeta_salida = file.path(tempdir(), strrep("a", 100), strrep("b", 100)))),
    "240 caracteres"
  )

  f <- tempfile(fileext = ".rds")
  on.exit(unlink(f), add = TRUE)
  saveRDS(esc, f)
  expect_error(combinar_bandas(readRDS(f)), "otra sesi\u00f3n")
  res <- suppressWarnings(callado(combinar_bandas(esc, "urbano", guardar = FALSE)))
  saveRDS(res, f)
  expect_output(print(readRDS(f)), "otra sesi\u00f3n de R")
})

test_that("acepta la ruta de la escena comprimida o descomprimida, con los mismos valores", {
  tmp <- carpeta_prueba("ruta con acento \u00e1 ")
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)
  valores <- function(res) terra::values(res[[1L]]$reflectancia$urbano)

  for (caso in list(c("oli", "oli.tar", "oli.tar.gz"), c("s2_511.SAFE", "s2_0511.zip"))) {
    for (nombre in caso) {
      if (dir.exists(ruta_esc(nombre))) {
        ruta <- copiar_escena(nombre, tmp)
        variar_bandas(ruta)
      } else {
        ruta <- file.path(tmp, nombre)
        file.copy(ruta_esc(nombre), ruta)
      }
      directo <- suppressWarnings(callado(combinar_bandas(ruta, "urbano", guardar = FALSE)))
      abierta <- suppressWarnings(callado(leer_escenas(ruta)))
      con_objeto <- suppressWarnings(callado(combinar_bandas(abierta, "urbano", guardar = FALSE)))
      expect_s3_class(directo, "composiciones")
      expect_identical(names(directo), names(con_objeto))
      expect_identical(valores(directo), valores(con_objeto))
      expect_identical(directo[[1L]]$limites, con_objeto[[1L]]$limites)
    }
  }

  # Cuenta a mano: Landsat 8, DN * 0.0000275 - 0.2
  dir_oli <- file.path(tmp, "oli")
  directo <- callado(combinar_bandas(dir_oli, "urbano", guardar = FALSE))
  dn <- terra::values(terra::rast(banda(dir_oli, "_SR_B7\\.TIF$")))[, 1L]
  v <- valores(directo)[, 1L]
  hay <- !is.na(v)
  expect_true(any(hay))
  expect_equal(v[hay], dn[hay] * 0.0000275 - 0.2, tolerance = 1e-6)
})

test_that("con una ruta, el poligono recorta y los archivos quedan junto a la imagen", {
  tmp <- carpeta_prueba()
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)
  file.copy(ruta_esc("oli.tar"), tmp)
  ruta <- file.path(tmp, "oli.tar")
  md5 <- tools::md5sum(ruta)
  pol <- poligono_rect(500100, 500700, 2100100, 2100700)
  f <- file.path(tmp, "parque.gpkg")
  terra::writeVector(pol, f)

  # Las bandas de este .tar son parejas: avisa que se ven sin contraste
  sin_avisos <- function(expr) suppressWarnings(callado(expr))
  res <- sin_avisos(combinar_bandas(ruta, "urbano", poligono = f))[[1L]]
  completa <- sin_avisos(combinar_bandas(ruta, "urbano", guardar = FALSE))[[1L]]
  # 600 x 600 m con pixeles de 30 m: 20 x 20
  expect_lte(res$limites$pixeles[1L], 400)
  expect_lt(terra::ncell(res$reflectancia$urbano), terra::ncell(completa$reflectancia$urbano))
  expect_true(all(file.exists(res$archivos$ruta)))
  expect_match(res$archivos$ruta[1L], "/RES_COMPOSICIONES/[^/]+_parque/[^/]+_urbano_30m\\.tif$")
  expect_identical(
    normalizePath(dirname(dirname(dirname(res$archivos$ruta[1L]))), winslash = "/"),
    normalizePath(tmp, winslash = "/")
  )
  expect_identical(tools::md5sum(ruta), md5)

  objeto <- sin_avisos(combinar_bandas(ruta, "urbano", guardar = FALSE, poligono = pol))[[1L]]
  expect_identical(terra::values(objeto$reflectancia$urbano), terra::values(res$reflectancia$urbano))
})

test_that("con una carpeta o varias rutas combina todas las escenas", {
  tmp <- carpeta_prueba()
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)
  rutas <- c(copiar_escena("oli", tmp), copiar_escena("tm", tmp))
  for (d in rutas) variar_bandas(d)
  de_carpeta <- callado(combinar_bandas(tmp, "urbano", guardar = FALSE))
  de_rutas <- callado(combinar_bandas(rutas, "urbano", guardar = FALSE))
  expect_length(de_carpeta, 2L)
  expect_setequal(names(de_rutas), names(de_carpeta))
  expect_warning(
    una <- callado(combinar_bandas(c(rutas[1L], file.path(tmp, "falta.tar")), "urbano", guardar = FALSE)),
    "falta.tar"
  )
  expect_length(una, 1L)
})

test_that("leer_escenas guarda en meta el sufijo de la carpeta de resultados", {
  tmp <- carpeta_prueba()
  on.exit(unlink(tmp, recursive = TRUE, force = TRUE), add = TRUE)
  pol <- poligono_rect(500100, 500700, 2100100, 2100700)
  f <- file.path(tmp, "parque.gpkg")
  terra::writeVector(pol, f)
  sufijo <- function(...) callado(leer_escenas(ruta_esc("oli"), ...))[[1L]]$meta$sufijo
  expect_identical(sufijo(), "")
  expect_identical(sufijo(pol), "_recorte")
  expect_identical(sufijo(f), "_parque")
  s2 <- suppressWarnings(callado(leer_escenas(ruta_esc("s2_511.SAFE"), f)))
  expect_identical(s2[[1L]]$meta$sufijo, "_parque")

  esc <- callado(leer_escenas(ruta_esc("oli"), pol))[[1L]]
  esc$meta$sufijo <- NULL
  expect_identical(sufijo_de_escena(esc), "_recorte")
  esc$poligono <- NULL
  expect_identical(sufijo_de_escena(esc), "")
})
