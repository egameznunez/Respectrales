# Escena calculada de 10 x 10 pixeles, con valores y estados puestos a mano
mapa <- function(v, lado = 30, n = 10) {
  terra::rast(
    nrows = n, ncols = n, xmin = 0, xmax = n * lado, ymin = 0, ymax = n * lado,
    crs = "EPSG:32614", vals = v
  )
}

zona_rect <- function(..., id) {
  cajas <- list(...)
  zonas <- lapply(cajas, function(b) terra::as.polygons(terra::ext(b), crs = "EPSG:32614"))
  v <- do.call(rbind, zonas)
  v$id_unidad <- id
  v
}

escena_prueba <- function(valores = rep(0.5, 100), estado = rep(1, 100), indice = "NDVI",
                          grupo = "OLI", poligono = NULL, calidad = rep(64, 100),
                          aerosol = NULL) {
  r <- mapa(valores)
  s <- mapa(estado)
  names(r) <- names(s) <- indice
  esc <- structure(
    list(
      indices = list(r30 = r), estado = list(r30 = s), calidad = mapa(calidad),
      aerosol = if (!is.null(aerosol)) mapa(aerosol), poligono = poligono,
      meta = list(
        escena = "ESCENA", mision = "L8", grupo = grupo, zona = "026047",
        fecha = as.Date("2023-08-25"), calculo = list(indices = indice, conservar_sombras = FALSE)
      )
    ),
    class = "indices_escena"
  )
  structure(list(ESCENA = esc), class = "indices_calculados")
}

callado <- function(...) suppressMessages(diagnostico(...))

test_that("las estadisticas coinciden con la cuenta a mano", {
  # 1, 2, 3 y 4 normales; 10 ajustado; el resto excluido
  v <- c(0.1, 0.2, 0.3, 0.4, 1, rep(NA, 95))
  e <- c(1, 1, 3, 1, 2, rep(11, 5), rep(12, 20), rep(13, 10), rep(14, 9), rep(15, 8), rep(21, 7), rep(22, 6), rep(23, 5), rep(0, 25))
  d <- callado(escena_prueba(v, e), min_pixeles_validos = 1, min_porcentaje_valido = 0)

  expect_equal(d$media, 0.25)
  expect_equal(d$desviacion, sqrt((0.15^2 + 0.05^2 + 0.05^2 + 0.15^2) / 4))
  expect_equal(c(d$minimo, d$maximo, d$pixeles_media), c(0.1, 0.4, 4))
  expect_equal(d$media_con_ajustados, 0.4)
  expect_equal(c(d$pixeles_zona, d$pixeles_validos, d$pixeles_ajustados, d$negativos_sin_ajustar), c(75, 5, 1, 1))
  expect_equal(d$porcentaje_ajustados, 20)
  expect_equal(
    unlist(d[c("sin_dato", "nube_sombra_nieve", "saturado", "aerosol_excluido", "sin_clasificar_excluido",
               "reflectancia_mayor_1", "denominador_casi_cero", "evi_fuera_de_rango")], use.names = FALSE),
    c(5, 20, 10, 9, 8, 7, 6, 5)
  )
  # Sin poligono, el porcentaje no cuenta los pixeles sin dato: 5 de 70
  expect_equal(d$porcentaje_valido, round(100 * 5 / 70, 2))
  expect_equal(d$area_valida_ha, 5 * 0.09)
  expect_equal(d$zona, "escena completa")
  expect_true(is.na(d$area_zona_ha))
  expect_true(is.na(d$media_sin_borde))
})

test_that("la confianza cambia justo en los limites", {
  con <- function(validos, excluidos, ...) {
    e <- c(rep(1, validos), rep(12, excluidos), rep(0, 100 - validos - excluidos))
    callado(escena_prueba(estado = e), ...)
  }
  expect_equal(con(30, 30)$confianza, "suficiente")
  expect_equal(con(30, 30)$aviso, "")
  expect_equal(con(29, 0)$confianza, "baja")
  expect_match(con(29, 0)$aviso, "La media usa 29 p\u00edxeles (m\u00ednimo 30)", fixed = TRUE)
  expect_equal(con(40, 41)$confianza, "baja")
  expect_match(con(40, 41)$aviso, "Solo 49.4 % de la zona", fixed = TRUE)
  expect_equal(con(29, 0, min_pixeles_validos = 29)$confianza, "suficiente")
  expect_match(con(0, 50)$aviso, "nube, sombra o nieve")
  expect_message(diagnostico(escena_prueba(estado = rep(12, 100))), "1 de 1 resultado tiene confianza baja")
})

test_that("cada zona lleva su fila y su orilla", {
  # Zona a: 6 x 6 pixeles; zona b: 2 x 2; zona c: no toca ningun centro
  z <- zona_rect(c(0, 180, 120, 300), c(240, 300, 0, 60), c(200, 205, 200, 205), id = c("a", "b", "c"))
  v <- matrix(0, 10, 10, byrow = TRUE)
  v[1:6, 1:6] <- 1
  v[2:5, 2:5] <- 3
  d <- callado(escena_prueba(as.vector(t(v)), poligono = z), buffer_interno = 1, min_pixeles_validos = 4)

  expect_equal(d$zona, c("a", "b", "c"))
  expect_equal(d$pixeles_zona, c(36, 4, 0))
  expect_equal(d$media[1:2], c((20 * 1 + 16 * 3) / 36, 0))
  expect_equal(d$pixeles_sin_borde, c(16, 0, 0))
  expect_equal(d$media_sin_borde, c(3, NA, NA))
  expect_equal(d$buffer_m, c(30, 30, 30))
  expect_equal(d$area_zona_ha[1], 3.24, tolerance = 0.01)
  expect_equal(d$confianza, c("suficiente", "baja", "baja"))
  expect_match(d$aviso[2], "Sin la orilla quedan 0")
  expect_match(d$aviso[3], "ning\u00fan centro de p\u00edxel")

  d2 <- callado(escena_prueba(as.vector(t(v)), poligono = z), buffer_interno = 2, min_pixeles_validos = 4)
  expect_equal(d2$pixeles_sin_borde[1], 4)
  expect_message(diagnostico(escena_prueba(), buffer_interno = 1), "no hay orilla")
})

test_that("el porcentaje con poligono cuenta tambien lo que no tiene dato", {
  z <- zona_rect(c(0, 300, 0, 300), id = "a")
  d <- callado(escena_prueba(estado = c(rep(11, 60), rep(1, 40)), poligono = z))
  expect_equal(d$porcentaje_valido, 40)
  expect_equal(d$confianza, "baja")
})

test_that("aerosol de Landsat 8 y 9 en agua", {
  # 20 de agua y 80 de tierra; agua = bit 7 (128)
  qa <- c(rep(128 + 64, 20), rep(64, 80))
  aer <- function(agua, tierra) c(rep(192, agua), rep(64, 20 - agua), rep(228, tierra), rep(130, 80 - tierra))
  con <- function(agua, tierra) callado(escena_prueba(indice = "NDWI", calidad = qa, aerosol = aer(agua, tierra)))

  expect_equal(con(10, 0)$aviso, "")
  expect_match(con(11, 7)$aviso, "55.0 % del agua tiene aerosol alto y 8.8 % de la tierra: quiz\u00e1 es una limitaci\u00f3n")
  expect_match(con(11, 8)$aviso, "bruma o humo")
  d <- con(11, 8)
  expect_equal(c(d$aerosol_alto, d$aerosol_alto_agua, d$aerosol_alto_tierra), c(19, 55, 10))
  expect_equal(d$confianza, "suficiente")
  # La nube no cuenta
  qa_nube <- c(rep(128 + 8, 20), rep(64, 80))
  expect_true(is.na(callado(escena_prueba(indice = "NDWI", calidad = qa_nube, aerosol = aer(20, 0)))$aerosol_alto_agua))
})

test_that("el aviso de agua compara con la tierra de todo el rectangulo", {
  # La zona solo tiene agua (dos primeros renglones)
  z <- zona_rect(c(0, 300, 240, 300), id = "lago")
  qa <- c(rep(192, 20), rep(64, 80))
  e <- escena_prueba(indice = "NDWI", calidad = qa, aerosol = c(rep(192, 20), rep(64, 80)), poligono = z)
  d <- callado(e, min_pixeles_validos = 10)
  expect_true(is.na(d$aerosol_alto_tierra))
  expect_equal(d$aerosol_alto_tierra_imagen, 0)
  expect_match(d$aviso, "limitaci\u00f3n del algoritmo")
})

test_that("aerosol de Landsat 8 y 9 en vegetacion y manglares", {
  con <- function(n, indice) callado(escena_prueba(indice = indice, aerosol = c(rep(192, n), rep(64, 100 - n))))
  expect_equal(con(10, "NDVI")$aviso, "")
  expect_match(con(11, "NDVI")$aviso, "11.0 % de la tierra tiene aerosol alto")
  expect_match(con(11, "MMRI")$aviso, "11.0 % de la tierra tiene aerosol alto")
  expect_equal(con(11, "NDWI")$aviso, "")
})

test_that("aerosol de Landsat 4 a 7: media, percentil 90 y mayor que 0.3", {
  d <- callado(escena_prueba(grupo = "ETM", aerosol = c(rep(0, 50), rep(0.3, 39), rep(0.5, 11))))
  expect_equal(d$aerosol_media, (39 * 0.3 + 11 * 0.5) / 100)
  # Posicion 1 + 99 * 0.9 = 90.1: el valor 90 es 0.5
  expect_equal(d$aerosol_p90, 0.5)
  expect_equal(d$aerosol_mayor_03, 11)
  expect_true(is.na(d$aerosol_alto))
  expect_equal(d$aviso, "")
})

test_that("Sentinel-2: AOT constante y clase 7 en 10 y 20 m", {
  r10 <- mapa(rep(0.5, 400), 10, 20)
  s10 <- mapa(c(rep(12, 20), rep(1, 380)), 10, 20)
  names(r10) <- names(s10) <- "NDVI"
  r20 <- mapa(rep(0.2, 100), 20)
  s20 <- mapa(rep(1, 100), 20)
  names(r20) <- names(s20) <- "NDMI"
  x <- escena_prueba(grupo = "S2")
  x[[1]]$indices <- list(r10 = r10, r20 = r20)
  x[[1]]$estado <- list(r10 = s10, r20 = s20)
  # Primer renglon de 20 m sin clasificar: 10 pixeles de 20 m, 40 de 10 m
  x[[1]]$calidad <- mapa(c(rep(7, 10), rep(4, 90)), 20)
  x[[1]]$aerosol <- mapa(rep(0.112, 100), 20)
  d <- callado(x)
  expect_equal(d$indice, c("NDVI", "NDMI"))
  expect_equal(d$resolucion_m, c(10, 20))
  # A 10 m la mitad de esos 40 pixeles esta excluida por otra causa
  expect_equal(d$sin_clasificar_conservado, c(20, 10))
  expect_match(d$aviso[1], "mismo valor en toda la imagen")

  x[[1]]$aerosol <- mapa(c(0.113, rep(0.112, 99)), 20)
  expect_equal(callado(x)$aviso, c("", ""))
})

test_that("funciona con calcular_indices() y coincide con su conteo", {
  esc <- suppressWarnings(suppressMessages(leer_escenas(testthat::test_path("fixtures", "esc", "oli"))))
  res <- suppressWarnings(suppressMessages(calcular_indices(esc, c("vegetacion", "agua"))))
  d <- callado(res)
  ct <- res[[1]]$conteo
  for (i in seq_len(nrow(d))) {
    fila <- ct[ct$indice == d$indice[i], ]
    expect_equal(d$pixeles_validos[i], sum(fila$pixeles[fila$codigo %in% 1:3]))
    expect_equal(d$nube_sombra_nieve[i], sum(fila$pixeles[fila$codigo == 12]))
  }
  expect_identical(callado(res[[1]]), d)
  salida <- capture.output(print(d))
  expect_true(any(grepl("porcentaje_valido", salida)))
  expect_true(any(grepl("Tabla completa", salida)))
  expect_output(print(d[c("indice", "media")]), "media")
})

test_that("los errores dicen que hacer", {
  expect_error(diagnostico(), "Falta indicar 'indices'")
  expect_error(diagnostico(5), "calcular_indices")
  expect_error(diagnostico(data.frame(a = 1)), "calcular_indices")
  x <- escena_prueba()
  expect_error(diagnostico(x, buffer_interno = 1.5), "buffer_interno")
  expect_error(diagnostico(x, buffer_interno = -1), "buffer_interno")
  expect_error(diagnostico(x, min_pixeles_validos = "30"), "min_pixeles_validos")
  expect_error(diagnostico(x, min_porcentaje_valido = 101), "de 0 a 100")
})
