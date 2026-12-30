carpeta_interactiva_tmp <- function(..., entorno = parent.frame()) {
  d <- tempfile("im\u00e1genes interactivo ")
  dir.create(d, recursive = TRUE)
  do.call(
    on.exit,
    list(bquote(unlink(.(d), recursive = TRUE, force = TRUE)), add = TRUE),
    envir = entorno
  )
  for (f in c(...)) {
    file.copy(testthat::test_path("fixtures", "esc", f), d, recursive = TRUE)
  }
  normalizePath(d, winslash = "/", mustWork = TRUE)
}

secuencia_pi <- function(valores) {
  i <- 0L
  function(...) {
    i <<- i + 1L
    if (i > length(valores)) {
      stop("Se acabaron los valores simulados.", call. = FALSE)
    }
    valores[[i]]
  }
}

test_that("cancelar en cada paso devuelve NULL sin crear ni cambiar archivos", {
  carpeta <- carpeta_interactiva_tmp("oli", "etm")
  antes <- sort(list.files(carpeta, recursive = TRUE, all.files = TRUE))

  verificar_cancelacion <- function(expr_fn) {
    mensajes <- character()
    vis <- withCallingHandlers(
      withVisible(expr_fn()),
      message = function(m) {
        mensajes <<- c(mensajes, conditionMessage(m))
        invokeRestart("muffleMessage")
      }
    )
    expect_false(vis$visible)
    expect_null(vis$value)
    expect_true(any(grepl(
      "No se proces\u00f3 nada: cancelaste o no elegiste ninguna opci\u00f3n\\.",
      mensajes
    )))
    expect_false(any(grepl("Para repetirlo sin ventanas", mensajes, fixed = TRUE)))
    expect_identical(
      sort(list.files(carpeta, recursive = TRUE, all.files = TRUE)),
      antes
    )
  }

  # 1) Cancelar en elegir carpeta
  local_mocked_bindings(
    hay_persona = function() TRUE,
    tipo_de_ventanas = function() "consola",
    elegir_carpeta = function(titulo) NULL
  )
  verificar_cancelacion(procesar_interactivo)

  # 2) Cancelar en cada lista (imagenes, Landsat distintos, poligono, indices, salida, confirmar)
  pasos_ok <- list(
    1L, # Imagenes: TODAS
    11L, # Indices: NDVI
    1L, # Landsat distintos: Comparar las fechas
    2L, # Recortar a tu zona: No
    1L, # Donde guardar: Junto a las imagenes
    1L  # Empezar: Si
  )
  for (k in seq_along(pasos_ok)) {
    resp <- pasos_ok[seq_len(k)]
    resp[k] <- list(NULL)
    local_mocked_bindings(
      hay_persona = function() TRUE,
      tipo_de_ventanas = function() "consola",
      elegir_carpeta = function(titulo) carpeta,
      elegir_de_lista = secuencia_pi(resp)
    )
    verificar_cancelacion(procesar_interactivo)
  }

  # 3) Cancelar en selector de poligono
  local_mocked_bindings(
    hay_persona = function() TRUE,
    tipo_de_ventanas = function() "consola",
    elegir_carpeta = function(titulo) carpeta,
    elegir_de_lista = secuencia_pi(list(1L, 11L, 1L, 1L)),
    elegir_archivo_poligono = function(titulo) NULL
  )
  verificar_cancelacion(procesar_interactivo)

  # 4) Cancelar en selector de carpeta de salida
  local_mocked_bindings(
    hay_persona = function() TRUE,
    tipo_de_ventanas = function() "consola",
    elegir_carpeta = secuencia_pi(list(carpeta, NULL)),
    elegir_de_lista = secuencia_pi(list(1L, 11L, 1L, 2L, 2L))
  )
  verificar_cancelacion(procesar_interactivo)

  # 5) Elegir "No, cancelar" en confirmacion
  local_mocked_bindings(
    hay_persona = function() TRUE,
    tipo_de_ventanas = function() "consola",
    elegir_carpeta = function(titulo) carpeta,
    elegir_de_lista = secuencia_pi(list(1L, 11L, 1L, 2L, 1L, 2L))
  )
  verificar_cancelacion(procesar_interactivo)
})

test_that("con oli, NDVI y otra carpeta de salida da archivos y valores iguales a procesar_escenas()", {
  carpeta <- carpeta_interactiva_tmp("oli")

  sal_inter <- tempfile("salida interactiva \u00e1 ")
  sal_directa <- tempfile("salida directa \u00e1 ")
  dir.create(sal_inter, recursive = TRUE)
  dir.create(sal_directa, recursive = TRUE)
  on.exit(unlink(c(sal_inter, sal_directa), recursive = TRUE, force = TRUE), add = TRUE)

  sal_inter_norm <- normalizePath(sal_inter, winslash = "/", mustWork = TRUE)
  sal_directa_norm <- normalizePath(sal_directa, winslash = "/", mustWork = TRUE)

  local_mocked_bindings(
    hay_persona = function() TRUE,
    tipo_de_ventanas = function() "consola",
    elegir_carpeta = secuencia_pi(list(carpeta, sal_inter_norm)),
    elegir_de_lista = secuencia_pi(list(
      11L, # Indices: NDVI
      2L, # Recortar a tu zona: No, imagen completa
      2L, # Donde guardar: Elegir otra carpeta
      1L  # Empezar: Si
    ))
  )

  mensajes <- character()
  vis <- withCallingHandlers(
    suppressWarnings(withVisible(procesar_interactivo())),
    message = function(m) {
      mensajes <<- c(mensajes, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )

  expect_false(vis$visible)
  expect_identical(vis$value$estado$estado, "lista")
  expect_true(any(grepl("Para repetirlo sin ventanas, copia esto:", mensajes, fixed = TRUE)))
  expect_true(any(grepl("library(Respectrales)", mensajes, fixed = TRUE)))
  expect_true(any(grepl("procesar_escenas(", mensajes, fixed = TRUE)))

  suppressWarnings(suppressMessages(
    procesar_escenas(
      escenas        = carpeta,
      poligono       = NULL,
      indices        = "NDVI",
      carpeta_salida = sal_directa_norm
    )
  ))

  arch_inter <- sort(list.files(sal_inter_norm, recursive = TRUE))
  arch_directa <- sort(list.files(sal_directa_norm, recursive = TRUE))
  expect_identical(arch_inter, arch_directa)

  tif_inter <- arch_inter[grepl("_NDVI_.*\\.tif$", arch_inter)]
  tif_directa <- arch_directa[grepl("_NDVI_.*\\.tif$", arch_directa)]
  expect_length(tif_inter, 1L)
  expect_length(tif_directa, 1L)

  r_inter <- terra::rast(file.path(sal_inter_norm, tif_inter))
  r_directa <- terra::rast(file.path(sal_directa_norm, tif_directa))
  expect_identical(terra::values(r_inter), terra::values(r_directa))
})

test_that("con oli y etm al comparar fechas crea RES_MULTITEMP y no RES_INDICES", {
  carpeta <- carpeta_interactiva_tmp("oli", "etm")

  local_mocked_bindings(
    hay_persona = function() TRUE,
    tipo_de_ventanas = function() "consola",
    elegir_carpeta = function(titulo) carpeta,
    elegir_de_lista = secuencia_pi(list(
      1L, # Imagenes: TODAS
      11L, # Indices: NDVI
      1L, # Landsat distintos: Comparar las fechas
      2L, # Recortar a tu zona: No
      1L, # Donde guardar: Junto a las imagenes
      1L  # Empezar: Si
    ))
  )

  mensajes <- character()
  vis <- withCallingHandlers(
    suppressWarnings(withVisible(procesar_interactivo())),
    message = function(m) {
      mensajes <<- c(mensajes, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )

  expect_false(vis$visible)
  expect_identical(vis$value$estado$estado, c("lista", "lista"))
  expect_true(dir.exists(file.path(carpeta, "RES_MULTITEMP")))
  expect_false(dir.exists(file.path(carpeta, "RES_INDICES")))
  expect_false(dir.exists(file.path(carpeta, "RES_COMPOSICIONES")))
  expect_true(any(grepl("procesar_multitemp(", mensajes, fixed = TRUE)))
})

test_that("si el calculo falla, la instruccion equivalente se muestra de todos modos", {
  local_mocked_bindings(
    hay_persona = function() TRUE,
    preguntar_todo = function() {
      list(
        funcion = "procesar_escenas",
        args = list(
          escenas        = "/tmp/mis im\u00e1genes",
          poligono       = NULL,
          indices        = "NDVI",
          carpeta_salida = NULL
        ),
        tabla = NULL
      )
    },
    procesar_escenas = function(...) stop("fallo simulado", call. = FALSE)
  )

  mensajes <- character()
  err <- withCallingHandlers(
    tryCatch(procesar_interactivo(), error = function(e) e),
    message = function(m) {
      mensajes <<- c(mensajes, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )

  expect_s3_class(err, "error")
  expect_identical(conditionMessage(err), "fallo simulado")
  expect_true(any(grepl("Para repetirlo sin ventanas, copia esto:", mensajes, fixed = TRUE)))
  expect_true(any(grepl("library(Respectrales)", mensajes, fixed = TRUE)))
  expect_true(any(grepl('escenas = "/tmp/mis im\u00e1genes"', mensajes, fixed = TRUE)))
})

test_that("sin una persona se detiene con el mensaje esperado", {
  local_mocked_bindings(hay_persona = function() FALSE)

  err <- tryCatch(procesar_interactivo(), error = function(e) e)
  expect_s3_class(err, "error")
  expect_null(conditionCall(err))
  expect_identical(
    conditionMessage(err),
    paste0(
      "procesar_interactivo() necesita a una persona que responda y R se est\u00e1 ",
      "ejecutando solo. Abre R o RStudio y escribe procesar_interactivo(), o usa ",
      "procesar_escenas()."
    )
  )
})

test_that("combinaciones solas con etm y oli: crea solo las elegidas de ambas y la instruccion da lo mismo", {
  carpeta <- carpeta_interactiva_tmp("oli", "etm")
  salida <- carpeta_interactiva_tmp()

  correr <- function(respuestas) {
    local_mocked_bindings(
      hay_persona = function() TRUE,
      tipo_de_ventanas = function() "consola",
      elegir_carpeta = secuencia_pi(list(carpeta, salida)),
      elegir_de_lista = secuencia_pi(respuestas)
    )
    mensajes <- character()
    vis <- withCallingHandlers(
      suppressWarnings(withVisible(procesar_interactivo())),
      message = function(m) {
        mensajes <<- c(mensajes, conditionMessage(m))
        invokeRestart("muffleMessage")
      }
    )
    expect_false(vis$visible)
    expect_s3_class(vis$value, "composiciones")
    texto <- grep("Para repetirlo sin ventanas", mensajes, value = TRUE, fixed = TRUE)
    list(valor = vis$value, codigo = sub("^.*library\\(Respectrales\\)", "", texto))
  }

  # Todas, infrarrojo, sin poligono, otra carpeta, empezar
  res <- correr(list(1L, 7L, 2L, 2L, 1L))
  expect_length(res$valor, 2L)
  archivos <- sort(list.files(salida, recursive = TRUE))
  tifs <- archivos[grepl("[.]tif$", archivos)]
  expect_length(tifs, 2L)
  expect_true(all(grepl("infrarrojo", tifs)))
  expect_true(all(startsWith(archivos, "RES_COMPOSICIONES/")))
  expect_false(dir.exists(file.path(carpeta, "RES_COMPOSICIONES")))

  valores <- lapply(file.path(salida, tifs), function(f) terra::values(terra::rast(f)))
  unlink(file.path(salida, "RES_COMPOSICIONES"), recursive = TRUE)
  entorno <- new.env(parent = environment(procesar_interactivo))
  suppressWarnings(suppressMessages(eval(parse(text = res$codigo), entorno)))
  expect_identical(sort(list.files(salida, recursive = TRUE)), archivos)
  expect_identical(
    lapply(file.path(salida, tifs), function(f) terra::values(terra::rast(f))),
    valores
  )
})

test_that("la instruccion de solo color filtra las imagenes y lleva poligono y salida", {
  codigo <- texto_comando(list(
    funcion = "combinar_bandas",
    args = list(
      escenas        = "C:/mis im\u00e1genes",
      poligono       = "C:/zona.gpkg",
      combinacion    = "todas",
      lotes          = c("A", "B"),
      carpeta_salida = "C:/salida"
    )
  ))
  visto <- list()
  entorno <- new.env(parent = baseenv())
  entorno$leer_escenas <- function(escenas, poligono = NULL) {
    visto$escenas <<- escenas
    visto$poligono <<- poligono
    "abiertas"
  }
  entorno$combinar_bandas <- function(escenas, combinacion, carpeta_salida = NULL) {
    visto$final <<- list(escenas, combinacion, carpeta_salida)
  }
  entorno$buscar_escenas <- function(carpeta) {
    visto$carpeta <<- carpeta
    data.frame(escena = c("A", "B", "C"), n = 1:3)
  }
  eval(parse(text = codigo), entorno)

  expect_identical(visto$carpeta, "C:/mis im\u00e1genes")
  expect_identical(visto$escenas$escena, c("A", "B"))
  expect_identical(visto$poligono, "C:/zona.gpkg")
  expect_identical(visto$final, list("abiertas", "todas", "C:/salida"))
})

test_that("NDVI con infrarrojo en etm y oli: guarda la comparacion y los colores", {
  carpeta <- carpeta_interactiva_tmp("oli", "etm")
  local_mocked_bindings(
    hay_persona = function() TRUE,
    tipo_de_ventanas = function() "consola",
    elegir_carpeta = function(titulo) carpeta,
    # Todas, infrarrojo y NDVI, comparar, sin poligono, junto, empezar
    elegir_de_lista = secuencia_pi(list(1L, c(7L, 11L), 1L, 2L, 1L, 1L))
  )
  res <- suppressWarnings(suppressMessages(procesar_interactivo()))

  expect_identical(res$estado$estado, c("lista", "lista"))
  expect_s3_class(res$composiciones, "composiciones")
  expect_true(dir.exists(file.path(carpeta, "RES_MULTITEMP")))
  colores <- list.files(
    file.path(carpeta, "RES_COMPOSICIONES"), pattern = "[.]tif$", recursive = TRUE
  )
  expect_length(colores, 2L)
  expect_true(all(grepl("infrarrojo", colores)))
})
