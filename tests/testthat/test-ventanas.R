simulador_respuestas <- function(respuestas) {
  i <- 0L
  function(texto) {
    i <<- i + 1L
    if (i > length(respuestas)) {
      stop("Se acabaron las respuestas simuladas.", call. = FALSE)
    }
    respuestas[[i]]
  }
}

test_that("elegir_de_lista() en consola valida respuestas y devuelve entero para una sola opcion", {
  local_mocked_bindings(
    tipo_de_ventanas = function() "consola",
    leer_linea = simulador_respuestas(c("9", "x", "1 2", "2"))
  )

  mensajes <- character()
  res <- withCallingHandlers(
    elegir_de_lista(c("Uno", "Dos", "Tres"), "Elige una", varias = FALSE),
    message = function(m) {
      mensajes <<- c(mensajes, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )

  expect_identical(res, 2L)
  expect_true(any(grepl('No entend\u00ed "9"\\. Escribe solo n\u00fameros de la lista\\.', mensajes)))
  expect_true(any(grepl('No entend\u00ed "x"\\. Escribe solo n\u00fameros de la lista\\.', mensajes)))
  expect_true(any(grepl('No entend\u00ed "1 2"\\. Escribe solo n\u00fameros de la lista\\.', mensajes)))
})

test_that("elegir_de_lista() en consola devuelve posiciones en orden con varias opciones y NULL al cancelar", {
  local_mocked_bindings(
    tipo_de_ventanas = function() "consola",
    leer_linea = simulador_respuestas(c("3, 1"))
  )

  res <- suppressMessages(
    elegir_de_lista(c("Uno", "Dos", "Tres"), "Elige varias", varias = TRUE)
  )
  expect_identical(res, c(1L, 3L))

  local_mocked_bindings(
    tipo_de_ventanas = function() "consola",
    leer_linea = simulador_respuestas(c("3; 1 2"))
  )
  res_sep <- suppressMessages(
    elegir_de_lista(c("Uno", "Dos", "Tres"), "Elige varias", varias = TRUE)
  )
  expect_identical(res_sep, c(1L, 2L, 3L))

  local_mocked_bindings(
    tipo_de_ventanas = function() "consola",
    leer_linea = simulador_respuestas(c("0"))
  )
  res_cero <- suppressMessages(
    elegir_de_lista(c("Uno", "Dos", "Tres"), "Elige varias", varias = TRUE)
  )
  expect_null(res_cero)

  local_mocked_bindings(
    tipo_de_ventanas = function() "consola",
    leer_linea = simulador_respuestas(c(""))
  )
  res_vacio <- suppressMessages(
    elegir_de_lista(c("Uno", "Dos", "Tres"), "Elige una", varias = FALSE)
  )
  expect_null(res_vacio)
})

test_that("elegir_carpeta() en consola reintenta si no existe, quita comillas y devuelve NULL si esta vacio", {
  base_tmp <- tempfile("ventanas_dir_")
  dir_real <- file.path(base_tmp, "mis im\u00e1genes")
  dir.create(dir_real, recursive = TRUE)
  on.exit(unlink(base_tmp, recursive = TRUE), add = TRUE)

  no_existe <- file.path(base_tmp, "no_existe")
  con_comillas <- paste0('  "', dir_real, '"  ')

  local_mocked_bindings(
    tipo_de_ventanas = function() "consola",
    leer_linea = simulador_respuestas(c(no_existe, con_comillas))
  )

  mensajes <- character()
  res <- withCallingHandlers(
    elegir_carpeta("Elige la carpeta donde est\u00e1n tus im\u00e1genes"),
    message = function(m) {
      mensajes <<- c(mensajes, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )

  expect_identical(res, normalizePath(dir_real, winslash = "/", mustWork = FALSE))
  expect_true(any(grepl("No encontr\u00e9 esa carpeta\\. Revisa la ruta\\.", mensajes)))

  local_mocked_bindings(
    tipo_de_ventanas = function() "consola",
    leer_linea = simulador_respuestas(c("   "))
  )
  expect_null(suppressMessages(elegir_carpeta("Elige la carpeta donde est\u00e1n tus im\u00e1genes")))
})

test_that("elegir_archivo_poligono() en consola valida archivos y rechaza carpetas", {
  base_tmp <- tempfile("ventanas_arch_")
  dir.create(base_tmp, recursive = TRUE)
  on.exit(unlink(base_tmp, recursive = TRUE), add = TRUE)

  archivo_real <- file.path(base_tmp, "zona.gpkg")
  writeLines("prueba", archivo_real)
  no_existe <- file.path(base_tmp, "falta.shp")

  local_mocked_bindings(
    tipo_de_ventanas = function() "consola",
    leer_linea = simulador_respuestas(c(no_existe, base_tmp, paste0("'", archivo_real, "'")))
  )

  mensajes <- character()
  res <- withCallingHandlers(
    elegir_archivo_poligono("Elige el pol\u00edgono de tu zona (.shp, .kml, .kmz o .gpkg)"),
    message = function(m) {
      mensajes <<- c(mensajes, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )

  expect_identical(res, normalizePath(archivo_real, winslash = "/", mustWork = FALSE))
  expect_gte(sum(grepl("No encontr\u00e9 ese archivo\\. Revisa la ruta\\.", mensajes)), 2L)

  local_mocked_bindings(
    tipo_de_ventanas = function() "consola",
    leer_linea = simulador_respuestas(c(""))
  )
  expect_null(suppressMessages(elegir_archivo_poligono("Elige el pol\u00edgono de tu zona (.shp, .kml, .kmz o .gpkg)")))
})

test_that("cancelaciones de ventanas se convierten en NULL y errores pasan a la consola", {
  base_tmp <- tempfile("ventanas_fb_")
  dir.create(base_tmp, recursive = TRUE)
  on.exit(unlink(base_tmp, recursive = TRUE), add = TRUE)

  # Cancelaciones (NA, "", character(0)) -> NULL
  for (valor_cancel in list(NA_character_, "", character(0))) {
    local_mocked_bindings(
      tipo_de_ventanas = function() "tk",
      llamar_ventana_carpeta = function(tipo, titulo) valor_cancel,
      llamar_ventana_archivo_poligono = function(tipo, titulo) valor_cancel,
      llamar_ventana_lista = function(tipo, opciones, titulo, varias = FALSE, ...) valor_cancel
    )
    expect_null(elegir_carpeta("Carpeta"))
    expect_null(elegir_archivo_poligono("Archivo"))
    expect_null(elegir_de_lista(c("A", "B"), "Lista"))
  }

  # Error en ventana de carpeta cae a consola
  local_mocked_bindings(
    tipo_de_ventanas = function() "tk",
    llamar_ventana_carpeta = function(tipo, titulo) stop("fallo grafico"),
    leer_linea = simulador_respuestas(c(base_tmp))
  )
  mensajes_dir <- character()
  res_dir <- withCallingHandlers(
    elegir_carpeta("Carpeta"),
    message = function(m) {
      mensajes_dir <<- c(mensajes_dir, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_true(any(grepl(
    "No se pudo abrir la ventana\\. Responde aqu\u00ed, en la consola\\.",
    mensajes_dir
  )))
  expect_identical(res_dir, normalizePath(base_tmp, winslash = "/", mustWork = FALSE))

  # Error en ventana de archivo cae a consola
  arch_fb <- file.path(base_tmp, "poli.gpkg")
  writeLines("ok", arch_fb)
  local_mocked_bindings(
    tipo_de_ventanas = function() "windows",
    llamar_ventana_archivo_poligono = function(tipo, titulo) stop("fallo grafico"),
    leer_linea = simulador_respuestas(c(arch_fb))
  )
  mensajes_arch <- character()
  res_arch <- withCallingHandlers(
    elegir_archivo_poligono("Archivo"),
    message = function(m) {
      mensajes_arch <<- c(mensajes_arch, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_true(any(grepl(
    "No se pudo abrir la ventana\\. Responde aqu\u00ed, en la consola\\.",
    mensajes_arch
  )))
  expect_identical(res_arch, normalizePath(arch_fb, winslash = "/", mustWork = FALSE))

  # Error en ventana de lista cae a consola
  local_mocked_bindings(
    tipo_de_ventanas = function() "windows",
    llamar_ventana_lista = function(tipo, opciones, titulo, varias = FALSE, ...) stop("fallo grafico"),
    leer_linea = simulador_respuestas(c("2"))
  )
  mensajes_lista <- character()
  res_lista <- withCallingHandlers(
    elegir_de_lista(c("A", "B"), "Lista"),
    message = function(m) {
      mensajes_lista <<- c(mensajes_lista, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_true(any(grepl(
    "No se pudo abrir la ventana\\. Responde aqu\u00ed, en la consola\\.",
    mensajes_lista
  )))
  expect_identical(res_lista, 2L)

  # Seleccion valida en ventana de lista devuelve enteros ordenados
  local_mocked_bindings(
    tipo_de_ventanas = function() "tk",
    llamar_ventana_lista = function(tipo, opciones, titulo, varias = FALSE, ...) c("Tres", "Uno")
  )
  expect_identical(
    elegir_de_lista(c("Uno", "Dos", "Tres"), "Lista", varias = TRUE),
    c(1L, 3L)
  )
})

test_that("tipo_de_ventanas() devuelve consola sin DISPLAY en sistemas no Windows", {
  skip_if(identical(.Platform$OS.type, "windows"))

  anterior <- Sys.getenv("DISPLAY", unset = NA_character_)
  on.exit(
    if (is.na(anterior)) Sys.unsetenv("DISPLAY") else Sys.setenv(DISPLAY = anterior),
    add = TRUE
  )
  Sys.setenv(DISPLAY = "")

  expect_identical(tipo_de_ventanas(), "consola")
})

test_that("hay_persona() coincide con interactive()", {
  expect_identical(hay_persona(), interactive())
})

test_that("la letra y la lista crecen con la pantalla sin salirse de ella", {
  # 1080 / 54 = 20; 1800 / 54 = 33.3; el tope es 40; nunca menor que el sistema.
  expect_identical(tamano_letra_lista(1080, 12), 20L)
  expect_identical(tamano_letra_lista(1800, 12), 33L)
  expect_identical(tamano_letra_lista(4320, 12), 40L)
  expect_identical(tamano_letra_lista(600, 14), 14L)

  # Dos opciones cortas: no baja de 60 caracteres ni de 3 renglones.
  expect_identical(
    medidas_lista(80, 10, 20, 2, 1920, 1080),
    list(ancho = 60L, renglones = 3L)
  )
  # Opcion de 705 pixeles: 70.5 -> 71 caracteres, mas 2 de margen.
  expect_identical(
    medidas_lista(705, 10, 20, 15, 1920, 1080),
    list(ancho = 73L, renglones = 15L)
  )
  # Pantalla de 1000 x 600: caben 80 caracteres y 15 renglones.
  expect_identical(
    medidas_lista(3000, 10, 20, 100, 1000, 600),
    list(ancho = 80L, renglones = 15L)
  )
})

test_that("elegir_de_lista() entrega la explicacion a la ventana", {
  recibido <- NULL
  local_mocked_bindings(
    tipo_de_ventanas = function() "tk",
    llamar_ventana_lista = function(tipo, opciones, titulo, varias = FALSE,
                                    texto = NULL) {
      recibido <<- texto
      "B"
    }
  )
  expect_identical(elegir_de_lista(c("A", "B"), "Lista", texto = "Explica"), 2L)
  expect_identical(recibido, "Explica")
})

test_that("en Windows se usa la ventana propia y se conserva su cancelacion", {
  local_mocked_bindings(
    windows_tiene_tk = function() TRUE,
    ventana_lista_tk = function(opciones, titulo, varias = FALSE, texto = NULL) {
      if (varias) character() else paste(titulo, texto)
    }
  )
  expect_identical(
    llamar_ventana_lista("windows", c("A", "B"), "Lista", texto = "Explica"),
    "Lista Explica"
  )
  expect_identical(
    llamar_ventana_lista("windows", c("A", "B"), "Lista", varias = TRUE),
    character()
  )
})

test_that("informar() muestra el mensaje de inmediato en la consola de Windows", {
  veces <- 0L
  local_mocked_bindings(
    flush.console = function() veces <<- veces + 1L,
    .package = "utils"
  )
  expect_message(informar("Procesando ", 1, " de 2"), "Procesando 1 de 2", fixed = TRUE)
  expect_identical(veces, 1L)
})
