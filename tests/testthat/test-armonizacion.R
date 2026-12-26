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
