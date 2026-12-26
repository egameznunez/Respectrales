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
