tabla_escenas_prueba <- function(fechas, misiones, grupos, zonas, escenas) {
  n <- length(escenas)
  data.frame(
    n        = seq_len(n),
    fecha    = as.Date(fechas),
    satelite = ifelse(grupos == "S2", "Sentinel-2", "Landsat"),
    mision   = misiones,
    grupo    = grupos,
    zona     = zonas,
    escena   = escenas,
    formato  = rep("carpeta", n),
    ruta     = file.path("/tmp/sim", escenas),
    stringsAsFactors = FALSE
  )
}

simulador_secuencia <- function(valores) {
  i <- 0L
  function(...) {
    i <<- i + 1L
    if (i > length(valores)) {
      stop("Se acabaron los valores simulados.", call. = FALSE)
    }
    valores[[i]]
  }
}

test_that("texto_comando() escapa comillas y diagonales, deja acentos, omite NULL y se evalua igual", {
  ruta_rara <- 'C:\\mis "im\u00e1genes"\\a\u00f1o 2025'
  pol_raro <- 'C:/zona "norte"/pol\u00edgono.gpkg'
  elegido <- list(
    funcion = "procesar_escenas",
    args = list(
      escenas        = ruta_rara,
      poligono       = pol_raro,
      indices        = c("agua", "NDMI"),
      lotes          = "2023-08-25",
      carpeta_salida = NULL
    )
  )

  cmd <- texto_comando(elegido)

  expect_true(grepl("im\u00e1genes", cmd, fixed = TRUE))
  expect_true(grepl("a\u00f1o", cmd, fixed = TRUE))
  expect_false(grepl("carpeta_salida", cmd, fixed = TRUE))

  expr <- parse(text = cmd)[[1L]]
  expect_identical(as.character(expr[[1L]]), "procesar_escenas")
  eval_args <- lapply(as.list(expr)[-1L], eval, envir = baseenv())
  expect_identical(
    eval_args,
    list(
      escenas  = ruta_rara,
      poligono = pol_raro,
      indices  = c("agua", "NDMI"),
      lotes    = "2023-08-25"
    )
  )

  # Verifica formato exacto con poligono y carpeta_salida en NULL
  elegido_ficha <- list(
    funcion = "procesar_escenas",
    args = list(
      escenas        = "C:/mis im\u00e1genes",
      poligono       = NULL,
      indices        = c("agua", "NDMI"),
      lotes          = "2023-08-25",
      carpeta_salida = NULL
    )
  )
  esperado <- paste(
    "procesar_escenas(",
    '  escenas = "C:/mis im\u00e1genes",',
    "  indices = c(",
    '    "agua",',
    '    "NDMI"',
    "  ),",
    '  lotes = "2023-08-25"',
    ")",
    sep = "\n"
  )
  expect_identical(texto_comando(elegido_ficha), esperado)
})

test_that("calcular_lotes() distingue todas, fechas unicas y nombres de escena", {
  tabla <- tabla_escenas_prueba(
    fechas   = c("2020-01-01", "2020-01-01", "2021-05-05"),
    misiones = c("L8", "L8", "L8"),
    grupos   = c("OLI", "OLI", "OLI"),
    zonas    = c("020049", "020050", "020049"),
    escenas  = c("A", "B", "C")
  )

  expect_null(calcular_lotes(tabla, tabla))
  expect_identical(calcular_lotes(tabla, tabla[3L, , drop = FALSE]), "2021-05-05")
  expect_identical(calcular_lotes(tabla, tabla[1:2, , drop = FALSE]), "2020-01-01")
  expect_identical(calcular_lotes(tabla, tabla[c(1L, 3L), , drop = FALSE]), c("A", "C"))

  # Los valores devueltos seleccionan exactamente las mismas filas con elegir_lotes()
  expect_identical(elegir_lotes(tabla, "2021-05-05")$escena, "C")
  expect_identical(elegir_lotes(tabla, "2020-01-01")$escena, c("A", "B"))
  expect_identical(elegir_lotes(tabla, c("A", "C"))$escena, c("A", "C"))
})

test_that("opciones_indices() y simplificar_indices() siguen el catalogo y quitan repetidos", {
  opc_s2 <- opciones_indices(TRUE)
  opc_ls <- opciones_indices(FALSE)

  expect_length(opc_s2$claves, 17L)
  expect_length(opc_s2$etiquetas, 17L)
  expect_length(opc_ls$claves, 15L)
  expect_length(opc_ls$etiquetas, 15L)

  expect_true(all(c("NDRE", "NDCI") %in% opc_s2$claves))
  expect_false(any(c("NDRE", "NDCI") %in% opc_ls$claves))
  expect_false(any(grepl("NDRE|NDCI", opc_ls$etiquetas)))

  expect_identical(
    simplificar_indices(c("todos", "agua", "NDVI", "MVI")),
    c("todos", "MVI")
  )
  expect_identical(
    simplificar_indices(c("agua", "NDVI", "NDMI")),
    c("agua", "NDMI")
  )
  expect_identical(
    simplificar_indices(c("vegetacion", "agua")),
    c("vegetacion", "agua")
  )
})

test_that("etiquetas_imagenes() distingue imagenes con misma fecha, mision y zona", {
  tabla <- tabla_escenas_prueba(
    fechas   = c("2025-03-08", "2025-03-08", "2025-04-01"),
    misiones = c("L8", "L8", "L8"),
    grupos   = c("OLI", "OLI", "OLI"),
    zonas    = c("020049", "020049", "020049"),
    escenas  = c("LC08_020049_20250308_T1", "LC08_020049_20250308_T2", "LC08_020049_20250401_T1")
  )

  etiq <- etiquetas_imagenes(tabla)
  expect_length(unique(etiq), 3L)
  expect_true(grepl("LC08_020049_20250308_T1", etiq[1L], fixed = TRUE))
  expect_true(grepl("LC08_020049_20250308_T2", etiq[2L], fixed = TRUE))
  expect_identical(etiq[3L], "2025-04-01  L8  020049")
})

test_that("eleccion de funcion: OLI+OLI sin preguntar, TM+OLI y ETM+OLI a multitemp, S2+OLI vuelve a elegir", {
  # 1) OLI con OLI -> procesar_escenas sin preguntar funcion
  tabla_oli <- tabla_escenas_prueba(
    fechas   = c("2023-01-10", "2023-08-25"),
    misiones = c("L8", "L9"),
    grupos   = c("OLI", "OLI"),
    zonas    = c("020049", "020049"),
    escenas  = c("L8_A", "L9_B")
  )
  titulos_vistos <- character()
  listas_oli <- list(
    c(1L, 2L), # Imagenes: TODAS junto con otra -> todas
    2L,        # Poligono: imagen completa
    1L,        # Indices: todos
    2L,        # Imagenes de color: solo color verdadero
    1L,        # Guardar: junto a las imagenes
    1L         # Empezar: si
  )
  i_oli <- 0L
  local_mocked_bindings(
    tipo_de_ventanas = function() "consola",
    elegir_carpeta = function(titulo) "/tmp/oli",
    buscar_escenas = function(carpeta) tabla_oli,
    elegir_de_lista = function(opciones, titulo, varias = FALSE, ...) {
      titulos_vistos <<- c(titulos_vistos, titulo)
      i_oli <<- i_oli + 1L
      listas_oli[[i_oli]]
    }
  )

  res_oli <- suppressMessages(preguntar_todo())
  expect_identical(res_oli$funcion, "procesar_escenas")
  expect_false("Landsat distintos" %in% titulos_vistos)
  expect_false("No se pueden mezclar" %in% titulos_vistos)
  expect_identical(nrow(res_oli$tabla), 2L)
  expect_false("lotes" %in% names(res_oli$args))
  expect_identical(res_oli$args$combinacion, "color_verdadero")
  expect_true("poligono" %in% names(res_oli$args))
  expect_null(res_oli$args$poligono)
  expect_true("carpeta_salida" %in% names(res_oli$args))
  expect_null(res_oli$args$carpeta_salida)

  # 2) TM con OLI -> procesar_multitemp (sin mencionar Landsat 7)
  tabla_tm_oli <- tabla_escenas_prueba(
    fechas   = c("2005-06-01", "2023-08-25"),
    misiones = c("L5", "L8"),
    grupos   = c("TM", "OLI"),
    zonas    = c("020049", "020049"),
    escenas  = c("L5_A", "L8_B")
  )
  local_mocked_bindings(
    tipo_de_ventanas = function() "consola",
    elegir_carpeta = function(titulo) "/tmp/tm_oli",
    buscar_escenas = function(carpeta) tabla_tm_oli,
    elegir_de_lista = simulador_secuencia(list(
      1L, # Imagenes: TODAS
      1L, # Landsat distintos: Comparar las fechas
      2L, # Poligono: imagen completa
      1L, # Indices: todos
      1L, # Guardar: junto a las imagenes
      1L  # Empezar: si
    ))
  )
  msgs_tm <- character()
  res_tm <- withCallingHandlers(
    preguntar_todo(),
    message = function(m) {
      msgs_tm <<- c(msgs_tm, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_identical(res_tm$funcion, "procesar_multitemp")
  expect_false("combinacion" %in% names(res_tm$args))
  expect_true(any(grepl(
    "Elegiste Landsat de sensores distintos\\. Al comparar las fechas se calculan \u00edndices, sin im\u00e1genes de color\\. Si solo",
    msgs_tm
  )))

  # 3) ETM con OLI -> procesar_multitemp (mencionando ajuste de Landsat 7)
  tabla_etm_oli <- tabla_escenas_prueba(
    fechas   = c("2018-07-20", "2023-08-25"),
    misiones = c("L7", "L8"),
    grupos   = c("ETM", "OLI"),
    zonas    = c("020049", "020049"),
    escenas  = c("L7_A", "L8_B")
  )
  local_mocked_bindings(
    tipo_de_ventanas = function() "consola",
    elegir_carpeta = function(titulo) "/tmp/etm_oli",
    buscar_escenas = function(carpeta) tabla_etm_oli,
    elegir_de_lista = simulador_secuencia(list(1L, 1L, 2L, 1L, 1L, 1L))
  )
  msgs_etm <- character()
  res_etm <- withCallingHandlers(
    preguntar_todo(),
    message = function(m) {
      msgs_etm <<- c(msgs_etm, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_identical(res_etm$funcion, "procesar_multitemp")
  expect_true(any(grepl("Landsat 7 se ajustan para parecerse a Landsat 8 y 9", msgs_etm)))

  # 4) S2 con OLI -> vuelve a elegir sin buscar otra vez
  tabla_s2_oli <- tabla_escenas_prueba(
    fechas   = c("2023-05-01", "2023-08-25"),
    misiones = c("S2A", "L8"),
    grupos   = c("S2", "OLI"),
    zonas    = c("T14QMG", "020049"),
    escenas  = c("S2_A", "L8_B")
  )
  n_busquedas <- 0L
  local_mocked_bindings(
    tipo_de_ventanas = function() "consola",
    elegir_carpeta = function(titulo) "/tmp/s2_oli",
    buscar_escenas = function(carpeta) {
      n_busquedas <<- n_busquedas + 1L
      tabla_s2_oli
    },
    elegir_de_lista = simulador_secuencia(list(
      1L, # Imagenes: TODAS (mezcla S2 y OLI)
      1L, # No se pueden mezclar: Volver a elegir
      3L, # Imagenes: solo la segunda (L8_B)
      2L, # Poligono: imagen completa
      1L, # Indices: todos
      2L, # Imagenes de color: solo color verdadero
      1L, # Guardar: junto a las imagenes
      1L  # Empezar: si
    ))
  )
  res_s2 <- suppressMessages(preguntar_todo())
  expect_identical(n_busquedas, 1L)
  expect_identical(res_s2$funcion, "procesar_escenas")
  expect_identical(res_s2$tabla$escena, "L8_B")
  expect_identical(res_s2$args$lotes, "2023-08-25")
})

test_that("cancelar en cada lista o selector devuelve NULL", {
  tabla_mix <- tabla_escenas_prueba(
    fechas   = c("2018-07-20", "2023-08-25"),
    misiones = c("L7", "L8"),
    grupos   = c("ETM", "OLI"),
    zonas    = c("020049", "020049"),
    escenas  = c("L7_A", "L8_B")
  )
  tabla_s2_oli <- tabla_escenas_prueba(
    fechas   = c("2023-05-01", "2023-08-25"),
    misiones = c("S2A", "L8"),
    grupos   = c("S2", "OLI"),
    zonas    = c("T14QMG", "020049"),
    escenas  = c("S2_A", "L8_B")
  )

  # Cancelar al elegir carpeta
  local_mocked_bindings(
    tipo_de_ventanas = function() "consola",
    elegir_carpeta = function(titulo) NULL
  )
  expect_null(suppressMessages(preguntar_todo()))

  # Cancelar en "No hay imagenes ahi"
  local_mocked_bindings(
    tipo_de_ventanas = function() "consola",
    elegir_carpeta = function(titulo) "/tmp/vacia",
    buscar_escenas = function(carpeta) tabla_escenas_vacia(),
    elegir_de_lista = simulador_secuencia(list(2L))
  )
  expect_null(suppressMessages(preguntar_todo()))

  # Cancelar en "No se pueden mezclar"
  local_mocked_bindings(
    tipo_de_ventanas = function() "consola",
    elegir_carpeta = function(titulo) "/tmp/mix",
    buscar_escenas = function(carpeta) tabla_s2_oli,
    elegir_de_lista = simulador_secuencia(list(1L, NULL))
  )
  expect_null(suppressMessages(preguntar_todo()))

  # Cancelar en cada lista del flujo completo con Landsat distintos
  pasos_ok <- list(
    1L, # 1: Imagenes
    1L, # 2: Landsat distintos
    2L, # 3: Poligono (no)
    1L, # 4: Indices
    1L, # 5: Guardar (junto a imagenes)
    1L  # 6: Confirmar
  )
  for (k in seq_along(pasos_ok)) {
    resp <- pasos_ok[seq_len(k)]
    resp[k] <- list(NULL)
    local_mocked_bindings(
      tipo_de_ventanas = function() "consola",
      elegir_carpeta = function(titulo) "/tmp/mix",
      buscar_escenas = function(carpeta) tabla_mix,
      elegir_de_lista = simulador_secuencia(resp)
    )
    expect_null(suppressMessages(preguntar_todo()))
  }

  # Cancelar en selector de archivo de poligono cancela todo
  local_mocked_bindings(
    tipo_de_ventanas = function() "consola",
    elegir_carpeta = function(titulo) "/tmp/mix",
    buscar_escenas = function(carpeta) tabla_mix,
    elegir_de_lista = simulador_secuencia(list(1L, 1L, 1L)),
    elegir_archivo_poligono = function(titulo) NULL
  )
  expect_null(suppressMessages(preguntar_todo()))

  # Cancelar en selector de carpeta de salida cancela todo
  local_mocked_bindings(
    tipo_de_ventanas = function() "consola",
    elegir_carpeta = simulador_secuencia(list("/tmp/mix", NULL)),
    buscar_escenas = function(carpeta) tabla_mix,
    elegir_de_lista = simulador_secuencia(list(1L, 1L, 2L, 1L, 2L))
  )
  expect_null(suppressMessages(preguntar_todo()))

  # Elegir "No, cancelar" en confirmacion devuelve NULL
  local_mocked_bindings(
    tipo_de_ventanas = function() "consola",
    elegir_carpeta = function(titulo) "/tmp/mix",
    buscar_escenas = function(carpeta) tabla_mix,
    elegir_de_lista = simulador_secuencia(list(1L, 1L, 2L, 1L, 1L, 2L))
  )
  expect_null(suppressMessages(preguntar_todo()))
})

test_that("reintenta tras carpeta vacia y tras archivo de poligono invalido usando fixtures reales", {
  dir_vacia <- tempfile("asist_vacia_")
  dir.create(dir_vacia, recursive = TRUE)
  on.exit(unlink(dir_vacia, recursive = TRUE), add = TRUE)

  dir_l8 <- normalizePath(test_path("fixtures", "l8"), winslash = "/", mustWork = TRUE)
  arch_malo <- normalizePath(test_path("fixtures", "poligonos", "texto.txt"), winslash = "/", mustWork = TRUE)
  arch_bueno <- normalizePath(test_path("fixtures", "poligonos", "cuadro.gpkg"), winslash = "/", mustWork = TRUE)
  dir_salida <- tempfile("asist_salida_")
  dir.create(dir_salida, recursive = TRUE)
  on.exit(unlink(dir_salida, recursive = TRUE), add = TRUE)
  dir_salida_norm <- normalizePath(dir_salida, winslash = "/", mustWork = TRUE)

  local_mocked_bindings(
    tipo_de_ventanas = function() "consola",
    elegir_carpeta = simulador_secuencia(list(dir_vacia, dir_l8, dir_salida_norm)),
    elegir_archivo_poligono = simulador_secuencia(list(arch_malo, arch_bueno)),
    elegir_de_lista = simulador_secuencia(list(
      1L, # No hay imagenes ahi: Elegir otra carpeta
      1L, # Recortar a tu zona: Si (elegira arch_malo -> falla)
      1L, # Recortar a tu zona: Si (elegira arch_bueno -> ok)
      5L, # Indices: NDVI (5a opcion: 4 familias + NDVI)
      2L, # Imagenes de color: solo color verdadero
      2L, # Donde guardar: Elegir otra carpeta
      1L  # Empezar: Si
    ))
  )

  mensajes <- character()
  res <- withCallingHandlers(
    preguntar_todo(),
    message = function(m) {
      mensajes <<- c(mensajes, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )

  expect_identical(res$funcion, "procesar_escenas")
  expect_identical(res$args$escenas, dir_l8)
  expect_identical(res$args$poligono, arch_bueno)
  expect_identical(res$args$indices, "NDVI")
  expect_identical(res$args$carpeta_salida, dir_salida_norm)
  expect_true(any(grepl("^Ese archivo no sirve\\. ", mensajes)))
})

test_that("los avisos de buscar_escenas() se muestran con informar() y se silencian como warning", {
  tabla_una <- tabla_escenas_prueba(
    fechas   = "2023-08-25",
    misiones = "L8",
    grupos   = "OLI",
    zonas    = "020049",
    escenas  = "L8_A"
  )

  local_mocked_bindings(
    buscar_escenas = function(carpeta) {
      avisar("Se omiti\u00f3 una escena Level-1C.")
      tabla_una
    }
  )

  mensajes <- character()
  expect_no_warning(
    res <- withCallingHandlers(
      buscar_escenas_en_asistente("/tmp/carpeta"),
      message = function(m) {
        mensajes <<- c(mensajes, conditionMessage(m))
        invokeRestart("muffleMessage")
      }
    )
  )
  expect_identical(nrow(res), 1L)
  expect_true(any(grepl("Se omiti\u00f3 una escena Level-1C\\.", mensajes)))
})

test_that("texto_resumen_eleccion() formatea una sola fecha y la quinta linea de procesar_multitemp()", {
  # Una sola fecha (1 imagen) con poligono completo y procesar_escenas
  elegido_una <- list(
    funcion = "procesar_escenas",
    args = list(
      escenas        = "/tmp/img",
      poligono       = "/tmp/zona/mi_poligono.gpkg",
      indices        = "NDVI",
      carpeta_salida = NULL
    ),
    tabla = tabla_escenas_prueba(
      fechas   = "2023-08-25",
      misiones = "L8",
      grupos   = "OLI",
      zonas    = "020049",
      escenas  = "L8_A"
    )
  )
  res_una <- texto_resumen_eleccion(elegido_una)
  lineas_una <- strsplit(res_una, "\n", fixed = TRUE)[[1L]]
  expect_length(lineas_una, 5L)
  expect_identical(lineas_una[1L], "Esto es lo que elegiste:")
  expect_identical(lineas_una[2L], "  Im\u00e1genes: 1 (L8), del 2023-08-25")
  expect_identical(lineas_una[3L], "  Zona: /tmp/zona/mi_poligono.gpkg")
  expect_identical(lineas_una[4L], "  \u00cdndices: NDVI")
  expect_identical(lineas_una[5L], "  Guardar en: junto a cada imagen")

  # Varias imagenes de la misma fecha
  elegido_misma_fecha <- list(
    funcion = "procesar_escenas",
    args = list(
      escenas        = "/tmp/img",
      poligono       = NULL,
      indices        = c("agua", "NDMI"),
      carpeta_salida = "/tmp/salida"
    ),
    tabla = tabla_escenas_prueba(
      fechas   = c("2023-08-25", "2023-08-25"),
      misiones = c("L8", "L8"),
      grupos   = c("OLI", "OLI"),
      zonas    = c("020049", "020050"),
      escenas  = c("L8_A", "L8_B")
    )
  )
  lineas_mf <- strsplit(texto_resumen_eleccion(elegido_misma_fecha), "\n", fixed = TRUE)[[1L]]
  expect_length(lineas_mf, 5L)
  expect_identical(lineas_mf[2L], "  Im\u00e1genes: 2 (L8), del 2023-08-25")
  expect_identical(lineas_mf[3L], "  Zona: la imagen completa")
  expect_identical(lineas_mf[5L], "  Guardar en: /tmp/salida")

  # Con procesar_multitemp(): rango de fechas y quinta linea exacta
  elegido_mt <- list(
    funcion = "procesar_multitemp",
    args = list(
      escenas        = "/tmp/img",
      poligono       = NULL,
      indices        = c("agua", "NDMI"),
      carpeta_salida = NULL
    ),
    tabla = tabla_escenas_prueba(
      fechas   = c("2018-07-20", "2023-08-25"),
      misiones = c("L7", "L8"),
      grupos   = c("ETM", "OLI"),
      zonas    = c("020049", "020049"),
      escenas  = c("L7_A", "L8_B")
    )
  )
  lineas_mt <- strsplit(texto_resumen_eleccion(elegido_mt), "\n", fixed = TRUE)[[1L]]
  expect_length(lineas_mt, 6L)
  expect_identical(lineas_mt[2L], "  Im\u00e1genes: 2 (L7, L8), del 2018-07-20 al 2023-08-25")
  expect_identical(
    lineas_mt[6L],
    "  Comparaci\u00f3n: Landsat de sensores distintos, sin imagen de color"
  )
})

test_that("la frase para elegir varias concuerda con imagenes y con indices", {
  local_mocked_bindings(tipo_de_ventanas = function() "tk")
  expect_identical(frase_varias(), " Haz clic en cada una; otro clic la quita.")
  expect_identical(
    frase_varias(masculino = TRUE),
    " Haz clic en cada uno; otro clic lo quita."
  )
  local_mocked_bindings(
    tipo_de_ventanas = function() "windows",
    windows_tiene_tk = function() TRUE
  )
  expect_identical(frase_varias(), " Haz clic en cada una; otro clic la quita.")
  local_mocked_bindings(windows_tiene_tk = function() FALSE)
  expect_identical(
    frase_varias(masculino = TRUE),
    " Para elegir varios, mant\u00e9n presionada la tecla Ctrl y haz clic en cada uno."
  )
})

test_that("la ventana de confirmacion muestra el resumen", {
  recibido <- NULL
  local_mocked_bindings(
    texto_resumen_eleccion = function(elegido) "RESUMEN",
    elegir_de_lista = function(opciones, titulo, varias = FALSE, texto = NULL) {
      recibido <<- texto
      1L
    }
  )
  expect_true(suppressMessages(confirmar_eleccion(list())))
  expect_identical(recibido, "RESUMEN")
})

test_that("preguntar_combinaciones() permite una, varias o todas, siempre con color verdadero", {
  opc <- opciones_combinaciones()
  expect_identical(
    opc$claves,
    c("todas", "color_verdadero", "infrarrojo", "urbano", "vegetacion_ciudad", "incendios")
  )
  expect_length(opc$etiquetas, 6L)
  expect_false(anyNA(opc$etiquetas))
  expect_identical(opc$etiquetas[1:2], c(
    "TODAS las combinaciones",
    "Solo color verdadero - como se ve desde el aire"
  ))
  expect_identical(names(descripciones_combinaciones()), names(catalogo_combinaciones()))

  elegir <- function(pos) {
    local_mocked_bindings(
      tipo_de_ventanas = function() "consola",
      elegir_de_lista = function(opciones, titulo, varias = FALSE, texto = NULL) {
        expect_true(varias)
        pos
      }
    )
    suppressMessages(preguntar_combinaciones())
  }

  expect_identical(elegir(2L), "color_verdadero")
  expect_identical(elegir(3L), c("color_verdadero", "infrarrojo"))
  expect_identical(elegir(c(4L, 6L)), c("color_verdadero", "urbano", "incendios"))
  expect_identical(elegir(c(2L, 3L)), c("color_verdadero", "infrarrojo"))
  expect_identical(elegir(1L), "todas")
  expect_identical(elegir(c(1L, 3L)), "todas")
  expect_identical(elegir(3:6), "todas")
  expect_null(elegir(NULL))
})

test_that("las imagenes de color elegidas salen en el resumen y en la instruccion", {
  elegido <- list(
    funcion = "procesar_escenas",
    args = list(
      escenas        = "C:/im",
      poligono       = NULL,
      indices        = "NDVI",
      combinacion    = c("color_verdadero", "urbano"),
      carpeta_salida = NULL
    ),
    tabla = tabla_escenas_prueba("2023-08-25", "L8", "OLI", "020049", "L8_A")
  )
  lineas <- strsplit(texto_resumen_eleccion(elegido), "\n", fixed = TRUE)[[1L]]
  expect_identical(lineas[5L], "  Im\u00e1genes de color: color_verdadero, urbano")

  expr <- parse(text = texto_comando(elegido))[[1L]]
  expect_identical(eval(expr$combinacion, baseenv()), c("color_verdadero", "urbano"))
})

test_that("cancelar en las imagenes de color devuelve NULL", {
  tabla <- tabla_escenas_prueba("2023-08-25", "L8", "OLI", "020049", "L8_A")
  local_mocked_bindings(
    tipo_de_ventanas = function() "consola",
    elegir_carpeta = function(titulo) "/tmp/una",
    buscar_escenas = function(carpeta) tabla,
    elegir_de_lista = simulador_secuencia(list(2L, 1L, NULL))
  )
  expect_null(suppressMessages(preguntar_todo()))
})

test_that("con Landsat distintos se pueden pedir solo imagenes de color, sin preguntar indices", {
  tabla <- tabla_escenas_prueba(
    fechas   = c("2005-06-01", "2018-07-20", "2023-08-25"),
    misiones = c("L5", "L7", "L8"),
    grupos   = c("TM", "ETM", "OLI"),
    zonas    = rep("020049", 3L),
    escenas  = c("L5_A", "L7_B", "L8_C")
  )
  responder <- function(respuestas) {
    titulos <- character()
    siguiente <- simulador_secuencia(respuestas)
    local_mocked_bindings(
      tipo_de_ventanas = function() "consola",
      elegir_carpeta = function(titulo) "/tmp/landsat",
      buscar_escenas = function(carpeta) tabla,
      elegir_de_lista = function(opciones, titulo, ...) {
        titulos <<- c(titulos, titulo)
        siguiente()
      }
    )
    list(res = suppressMessages(preguntar_todo()), titulos = titulos)
  }

  # Todas, solo color, sin poligono, todas las combinaciones, junto, empezar
  todas <- responder(list(1L, 2L, 2L, 1L, 1L, 1L))
  expect_identical(todas$res$funcion, "combinar_bandas")
  expect_false("\u00cdndices" %in% todas$titulos)
  expect_false("indices" %in% names(todas$res$args))
  expect_false("lotes" %in% names(todas$res$args))
  expect_identical(todas$res$args$combinacion, "todas")
  lineas <- strsplit(texto_resumen_eleccion(todas$res), "\n", fixed = TRUE)[[1L]]
  expect_false(any(grepl("\u00cdndices:", lineas)))
  expect_identical(
    lineas[length(lineas)],
    "  Solo im\u00e1genes de color, sin \u00edndices ni ajustes"
  )

  # Solo L5 y L7: se guardan los nombres, no las fechas
  dos <- responder(list(c(2L, 3L), 2L, 2L, 3L, 1L, 1L))
  expect_identical(dos$res$args$lotes, c("L5_A", "L7_B"))
  expect_identical(dos$res$args$combinacion, c("color_verdadero", "infrarrojo"))

  # Volver a elegir es ahora la tercera opcion; con una sola va a procesar_escenas
  volver <- responder(list(1L, 3L, 4L, 2L, 1L, 2L, 1L, 1L))
  expect_identical(volver$res$funcion, "procesar_escenas")

  # Cancelar en cada paso
  pasos <- list(1L, 2L, 2L, 1L, 1L, 1L)
  for (k in seq_along(pasos)) {
    resp <- pasos[seq_len(k)]
    resp[k] <- list(NULL)
    expect_null(responder(resp)$res)
  }
})
