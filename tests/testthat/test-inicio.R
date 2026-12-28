test_that("el texto de inicio dice autor y como citar, y al final confirma que cargo", {
  version <- as.character(utils::packageVersion("Respectrales"))
  expect_identical(
    strsplit(texto_inicio(), "\n", fixed = TRUE)[[1L]],
    c(
      "Por Gamez Nu\u00f1ez, E. J. (2026). Para citarlo: citation(\"Respectrales\")",
      paste0("Respectrales ", version, " cargado correctamente.")
    )
  )
})

test_that("el texto de inicio se puede ocultar", {
  expect_message(mostrar_inicio(), class = "packageStartupMessage")
  expect_no_message(suppressPackageStartupMessages(mostrar_inicio()))
})

test_that("citation() da la misma cita que citar_datos()", {
  archivo <- system.file("CITATION", package = "Respectrales")
  expect_true(nzchar(archivo))
  meta <- list(
    Version = as.character(utils::packageVersion("Respectrales")),
    Encoding = "UTF-8"
  )
  cita <- utils::readCitationFile(archivo, meta = meta)
  expect_identical(attr(unclass(cita)[[1L]], "textVersion"), datos_paquete_cita()$cita)
})
