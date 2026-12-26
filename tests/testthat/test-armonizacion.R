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
