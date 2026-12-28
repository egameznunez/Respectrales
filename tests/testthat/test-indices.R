test_that("indices() devuelve las 13 filas en orden, sin celdas vacias y con formulas solo ASCII", {
  df <- indices()

  expect_s3_class(df, "data.frame")
  expect_identical(nrow(df), 13L)

  cols_esperadas <- c(
    "indice", "nombre", "familia", "formula", "bandas_sentinel2",
    "landsat", "para_que_sirve", "notas", "referencia"
  )
  expect_identical(names(df), cols_esperadas)

  orden_esperado <- c(
    "NDVI", "GNDVI", "SAVI", "EVI", "NDMI", "NDRE",
    "NDWI", "MNDWI", "NDTI", "NDCI", "FAI",
    "MMRI", "MVI"
  )
  expect_identical(df$indice, orden_esperado)

  for (col in cols_esperadas) {
    vals <- df[[col]]
    expect_type(vals, "character")
    expect_false(anyNA(vals), label = col)
    expect_true(all(nzchar(trimws(vals))), label = col)
  }

  # familia y landsat sin acentos
  expect_true(all(df$familia %in% c("vegetacion", "agua", "manglares")))
  expect_true(all(df$landsat %in% c("si", "no")))
  expect_identical(df$indice[df$landsat == "no"], c("NDRE", "NDCI"))

  # formula usa exclusivamente ASCII ("-", "*", "/", "abs()")
  expect_false(any(grepl("[^\\x00-\\x7F]", df$formula, perl = TRUE)))
  expect_match(df$formula[df$indice == "SAVI"], "\\*")
  expect_match(df$formula[df$indice == "MMRI"], "abs\\(")
  expect_match(df$formula[df$indice == "MVI"], "abs\\(")

  # DOI verificados presentes en referencia
  expect_match(df$referencia[df$indice == "GNDVI"], "10\\.1016/S0034-4257\\(96\\)00072-7")
  expect_match(df$referencia[df$indice == "EVI"],   "10\\.1016/S0034-4257\\(02\\)00096-2")
  # NIR y SWIR1 (1.55 a 1.75 um): Hardisky; Gao 1996 usa 0.86 y 1.24 um
  expect_match(df$referencia[df$indice == "NDMI"],  "^Hardisky et al\\. 1983, .*49\\(1\\), 85-92$")
  expect_match(df$referencia[df$indice == "NDRE"],  "10\\.1016/S0176-1617\\(11\\)81633-0")

  # Notas de manglares contienen advertencias clave del resumen
  for (m_idx in c("MMRI", "MVI")) {
    notas_m <- df$notas[df$indice == m_idx]
    expect_match(notas_m, "bajamar")
    expect_match(notas_m, "costera")
    expect_match(notas_m, "B8A")
  }
  expect_match(df$notas[df$indice == "MVI"], "palma")
})

test_that("indices() filtra por familia sin distinguir mayusculas ni acentos y agua incluye NDVI", {
  veg1 <- indices("vegetacion")
  veg2 <- indices("  VEGETACI\u00d3N ")
  expect_identical(veg1, veg2)
  expect_identical(veg1$indice, c("NDVI", "GNDVI", "SAVI", "EVI", "NDMI", "NDRE"))

  agua <- indices("AGUA")
  expect_identical(agua$indice, c("NDVI", "NDWI", "MNDWI", "NDTI", "NDCI", "FAI"))

  mang <- indices("Manglares")
  expect_identical(mang$indice, c("MMRI", "MVI"))

  todas_may <- indices("TODAS")
  expect_identical(todas_may, indices())

  # chartr() normaliza todos los acentos en espanol de manera determinista
  expect_identical(
    normalizar_texto_clave(" \u00c1\u00e9\u00cd\u00f3\u00da\u00fc\u00d1 "),
    "aeiouun"
  )
})

test_that("indices() rechaza familias inexistentes o invalidas con error claro", {
  expect_error(indices("suelo"), regexp = "no existe.*todas.*vegetacion.*agua.*manglares")
  expect_error(indices("todos"), regexp = "no existe")
  expect_error(indices(""), regexp = "familia")
  expect_error(indices(NA_character_), regexp = "familia")
  expect_error(indices(c("agua", "vegetacion")), regexp = "familia")
  expect_error(indices(123), regexp = "familia")
})
