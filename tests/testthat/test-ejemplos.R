# Las imágenes de ejemplo que se instalan con el paquete (inst/ejemplos)

test_that("las imágenes de ejemplo se encuentran con su fecha y su satélite", {
  carpeta <- system.file("ejemplos", package = "Respectrales")
  tabla <- suppressMessages(buscar_escenas(carpeta))
  expect_identical(tabla$mision, c("L7", "L8", "L9", "S2B"))
  expect_identical(
    format(tabla$fecha),
    c("2015-03-05", "2020-03-10", "2025-03-08", "2025-03-12")
  )
})

test_that("las zonas de ejemplo son un lago y un bosque", {
  archivo <- system.file("ejemplos", "zonas.gpkg", package = "Respectrales")
  zonas <- suppressMessages(leer_poligono(archivo, campo_id = "nombre"))
  expect_identical(zonas$id_unidad, c("lago", "bosque"))
})

test_that("en las imágenes de ejemplo el bosque es verde y el centro del lago es agua", {
  carpeta <- system.file("ejemplos", package = "Respectrales")
  tabla <- suppressMessages(buscar_escenas(carpeta))
  esc <- suppressMessages(leer_escenas(tabla[tabla$mision == "L8", ]))
  res <- suppressMessages(calcular_indices(esc, "NDVI"))
  ndvi <- res[[1]]$indices$r30$NDVI
  # Centro del lago (0.36, 0.40) y un punto del bosque (0.40, 0.90) de 3600 m
  puntos <- cbind(500000 + 3600 * c(0.36, 0.40), 2100000 + 3600 * c(0.40, 0.90))
  valores <- terra::extract(ndvi, puntos)[, 1]
  # Agua: (0.020 - 0.045) / (0.020 + 0.045) = -0.385
  # Bosque: (0.340 - 0.030) / (0.340 + 0.030) = 0.838
  expect_equal(valores, c(-0.385, 0.838), tolerance = 0.05)
})
