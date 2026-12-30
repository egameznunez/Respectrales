#' Frase de ayuda para selección múltiple según el tipo de ventana
#'
#' @param masculino Valor lógico; `TRUE` para "cada uno" (índices) y `FALSE` para
#'   "cada una" (imágenes).
#'
#' @return Cadena de texto con espacio inicial, o `""` en consola.
#' @noRd
frase_varias <- function(masculino = FALSE) {
  uno <- if (masculino) "uno" else "una"
  lo <- if (masculino) "lo" else "la"
  varios <- if (masculino) "varios" else "varias"
  tipo <- tipo_de_ventanas()
  if (identical(tipo, "windows") && windows_tiene_tk()) {
    tipo <- "tk"
  }
  switch(
    tipo,
    windows = paste0(
      " Para elegir ", varios,
      ", mant\u00e9n presionada la tecla Ctrl y haz clic en cada ", uno, "."
    ),
    tk = paste0(" Haz clic en cada ", uno, "; otro clic ", lo, " quita."),
    ""
  )
}

#' Buscar escenas mostrando avisos al momento y preparando la tabla de lote
#'
#' @param carpeta Ruta de la carpeta a revisar.
#'
#' @return `data.frame` preparado con `preparar_tabla_lote()`.
#' @noRd
buscar_escenas_en_asistente <- function(carpeta) {
  tabla <- withCallingHandlers(
    buscar_escenas(carpeta),
    warning = function(w) {
      informar(conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  preparar_tabla_lote(tabla)
}

#' Paso 1: pedir la carpeta con las imágenes
#'
#' @return Lista con `carpeta` y `tabla`, o `NULL` si se cancela.
#' @noRd
preguntar_carpeta <- function() {
  repeat {
    informar(
      "Elige la carpeta donde est\u00e1n tus im\u00e1genes. ",
      "Si no ves la ventana, b\u00fascala detr\u00e1s de R."
    )
    carpeta <- elegir_carpeta("Elige la carpeta donde est\u00e1n tus im\u00e1genes")
    if (is.null(carpeta)) {
      return(NULL)
    }

    tabla <- buscar_escenas_en_asistente(carpeta)
    if (nrow(tabla) > 0L) {
      return(list(carpeta = carpeta, tabla = tabla))
    }

    accion <- elegir_de_lista(
      c("Elegir otra carpeta", "Cancelar"),
      "No hay im\u00e1genes ah\u00ed",
      varias = FALSE
    )
    if (is.null(accion) || accion != 1L) {
      return(NULL)
    }
  }
}

#' Construir textos únicos para mostrar las imágenes en una lista
#'
#' Usa fecha, misión y zona separados por doble espacio; si dos filas quedan
#' iguales, agrega el nombre de la escena (`escena`) para distinguirlas.
#'
#' @param tabla `data.frame` de escenas.
#'
#' @return Vector de texto con una etiqueta por fila.
#' @noRd
etiquetas_imagenes <- function(tabla) {
  fechas <- format(as.Date(tabla$fecha), "%Y-%m-%d")
  etiquetas <- paste(fechas, tabla$mision, tabla$zona, sep = "  ")
  repetidas <- duplicated(etiquetas) | duplicated(etiquetas, fromLast = TRUE)
  if (any(repetidas)) {
    etiquetas[repetidas] <- paste0(
      etiquetas[repetidas], "  ", tabla$escena[repetidas]
    )
  }
  etiquetas
}

#' Paso 2: pedir qué imágenes procesar
#'
#' @param tabla Tabla completa de escenas encontradas.
#'
#' @return Subconjunto de `tabla`, o `NULL` si se cancela.
#' @noRd
preguntar_imagenes <- function(tabla) {
  if (nrow(tabla) == 1L) {
    return(tabla)
  }

  texto <- paste0("Elige las im\u00e1genes.", frase_varias())
  informar(texto)
  opciones <- c("TODAS", etiquetas_imagenes(tabla))
  pos <- elegir_de_lista(opciones, "Im\u00e1genes", varias = TRUE, texto = texto)
  if (is.null(pos)) {
    return(NULL)
  }
  if (1L %in% pos) {
    return(tabla)
  }
  tabla[pos - 1L, , drop = FALSE]
}

#' Decidir con qué función se hace lo elegido
#'
#' Los colores no se comparan, así que las combinaciones de bandas solas admiten
#' cualquier mezcla de satélites.
#'
#' @param elegidas Tabla con las imágenes elegidas.
#' @param que Lista de `preguntar_indices()`.
#'
#' @return `"procesar_escenas"`, `"procesar_multitemp"`, `"combinar_bandas"`,
#'   `"volver"` o `NULL` si se cancela.
#' @noRd
preguntar_funcion <- function(elegidas, que) {
  if (is.null(que$indices)) {
    return("combinar_bandas")
  }

  grupos <- unique(as.character(elegidas$grupo))
  if (length(grupos) <= 1L) {
    return("procesar_escenas")
  }

  if ("S2" %in% grupos) {
    texto <- paste0(
      "Elegiste im\u00e1genes de Sentinel-2 y de Landsat. ",
      "Sus valores no se deben comparar: elige solo las de un sat\u00e9lite. ",
      "Si solo quieres combinar bandas, elige todas y no marques \u00edndices."
    )
    informar(texto)
    accion <- elegir_de_lista(
      c("Volver a elegir", "Cancelar"),
      "No se pueden mezclar",
      varias = FALSE,
      texto = texto
    )
    if (identical(accion, 1L)) {
      return("volver")
    }
    return(NULL)
  }

  color <- if (is.null(que$combinacion)) {
    "Esta opci\u00f3n no crea im\u00e1genes de color."
  } else {
    "Las combinaciones de bandas se crean aparte, sin ajustes."
  }
  texto <- if ("ETM" %in% grupos) {
    paste0(
      "Elegiste Landsat de sensores distintos. Se pueden comparar: ",
      "los \u00edndices de vegetaci\u00f3n de Landsat 7 se ajustan para parecerse a ",
      "Landsat 8 y 9. ", color
    )
  } else {
    paste0(
      "Elegiste Landsat de sensores distintos. Se pueden comparar. ",
      color
    )
  }
  informar(texto)

  accion <- elegir_de_lista(
    c("Comparar las fechas", "Volver a elegir", "Cancelar"),
    "Landsat distintos",
    varias = FALSE,
    texto = texto
  )
  if (identical(accion, 1L)) {
    return("procesar_multitemp")
  }
  if (identical(accion, 2L)) {
    return("volver")
  }
  NULL
}

#' Pedir las imágenes y qué hacer, y volver a empezar si no se pueden mezclar
#'
#' @param tabla Tabla completa de escenas encontradas.
#'
#' @return Lista con `tabla` (elegidas), `funcion` y `que`, o `NULL` si se cancela.
#' @noRd
preguntar_imagenes_y_funcion <- function(tabla) {
  repeat {
    elegidas <- preguntar_imagenes(tabla)
    if (is.null(elegidas)) {
      return(NULL)
    }

    que <- preguntar_indices(elegidas$grupo)
    if (is.null(que)) {
      return(NULL)
    }

    funcion <- preguntar_funcion(elegidas, que)
    if (is.null(funcion)) {
      return(NULL)
    }
    if (identical(funcion, "volver")) {
      next
    }

    return(list(tabla = elegidas, funcion = funcion, que = que))
  }
}

#' Paso 4: preguntar si recortar con un polígono y validar el archivo
#'
#' @return Lista `list(poligono = ruta_o_NULL)`, o `NULL` si se cancela.
#' @noRd
preguntar_poligono <- function() {
  opciones <- c(
    "S\u00ed, elegir mi pol\u00edgono",
    "No, la imagen completa (tarda m\u00e1s)"
  )

  repeat {
    pos <- elegir_de_lista(opciones, "\u00bfRecortar a tu zona?", varias = FALSE)
    if (is.null(pos)) {
      return(NULL)
    }
    if (pos == 2L) {
      return(list(poligono = NULL))
    }

    ruta <- elegir_archivo_poligono(
      "Elige el pol\u00edgono de tu zona (.shp, .kml, .kmz o .gpkg)"
    )
    if (is.null(ruta)) {
      return(NULL)
    }

    revision <- tryCatch(
      {
        withCallingHandlers(
          leer_poligono(ruta),
          warning = function(w) {
            informar(conditionMessage(w))
            invokeRestart("muffleWarning")
          }
        )
        list(ok = TRUE, mensaje = "")
      },
      error = function(e) {
        list(ok = FALSE, mensaje = conditionMessage(e))
      }
    )

    if (revision$ok) {
      return(list(poligono = ruta))
    }

    informar("Ese archivo no sirve. ", revision$mensaje)
  }
}

#' Obtener las opciones de familias e índices a partir del catálogo
#'
#' @param hay_s2 Valor lógico: `TRUE` si hay imágenes Sentinel-2 elegidas.
#' @param cat Catálogo de `catalogo_indices()`.
#'
#' @return Lista con `claves` y `etiquetas`.
#' @noRd
opciones_indices <- function(hay_s2, cat = catalogo_indices()) {
  disponibles <- if (isTRUE(hay_s2)) {
    names(cat)
  } else {
    names(cat)[vapply(cat, function(x) identical(x$landsat, "si"), logical(1))]
  }

  familias_clave <- c("todos", "vegetacion", "agua", "manglares")
  familias_titulo <- c(
    todos      = "VEGETACI\u00d3N Y AGUA",
    vegetacion = "VEGETACI\u00d3N",
    agua       = "AGUA",
    manglares  = "MANGLARES"
  )

  etiquetas_familias <- vapply(familias_clave, function(clave) {
    siglas <- intersect(indices_por_grupo(clave, cat = cat), disponibles)
    paste0(familias_titulo[[clave]], ": ", paste(siglas, collapse = ", "))
  }, character(1), USE.NAMES = FALSE)

  etiquetas_indices <- vapply(disponibles, function(sigla) {
    paste0(sigla, " - ", cat[[sigla]]$nombre)
  }, character(1), USE.NAMES = FALSE)

  list(
    claves    = c(familias_clave, disponibles),
    etiquetas = c(etiquetas_familias, etiquetas_indices)
  )
}

#' Quitar familias e índices redundantes conservando familias primero
#'
#' `todos` incluye `vegetacion` y `agua`; cada familia incluye sus índices.
#' Si se eligen juntas `vegetacion` y `agua` sin `todos`, ambas se conservan.
#'
#' @param claves Vector de claves seleccionadas.
#' @param cat Catálogo de `catalogo_indices()`.
#'
#' @return Vector de texto sin duplicados ni elementos redundantes.
#' @noRd
simplificar_indices <- function(claves, cat = catalogo_indices()) {
  familias_orden <- c("todos", "vegetacion", "agua", "manglares")
  fams <- intersect(familias_orden, claves)
  inds <- intersect(names(cat), claves)

  if ("todos" %in% fams) {
    fams <- setdiff(fams, c("vegetacion", "agua"))
  }

  cubiertos <- unique(unlist(
    lapply(fams, indices_por_grupo, cat = cat),
    use.names = FALSE
  ))
  inds <- setdiff(inds, cubiertos)

  c(fams, inds)
}

#' Obtener las opciones de combinación de bandas a partir del catálogo
#'
#' @return Lista con `claves` y `etiquetas`. La primera opción son todas.
#' @noRd
opciones_combinaciones <- function() {
  nombres <- names(catalogo_combinaciones())
  textos <- unname(descripciones_combinaciones()[nombres])
  list(
    claves    = c("todas", nombres),
    etiquetas = c(
      paste0(
        "COMBINACI\u00d3N DE BANDAS, TODAS: ",
        paste(sub(" - .*$", "", textos), collapse = ", ")
      ),
      paste0("Combinaci\u00f3n de bandas: ", textos)
    )
  )
}

#' Paso 3: pedir los índices, las combinaciones de bandas o ambos
#'
#' Todo va en una sola lista: las familias, las combinaciones y cada índice.
#'
#' @param grupos Grupo de sensor de cada imagen elegida.
#'
#' @return Lista con `indices` (familias e índices simplificados) y `combinacion`
#'   (`"todas"` o los nombres elegidos), cada uno `NULL` si no se eligió; o `NULL`
#'   si se cancela.
#' @noRd
preguntar_indices <- function(grupos) {
  cat_lista <- catalogo_indices()
  ind <- opciones_indices("S2" %in% grupos, cat = cat_lista)
  com <- opciones_combinaciones()

  # Las combinaciones van tras las cuatro familias, para verlas sin bajar.
  familias <- 1:4
  etiquetas <- c(ind$etiquetas[familias], com$etiquetas, ind$etiquetas[-familias])
  claves <- c(ind$claves[familias], com$claves, ind$claves[-familias])

  texto <- paste0(
    "Elige \u00edndices, combinaciones de bandas o ambos: un grupo o los que quieras.",
    if (length(unique(grupos)) == 1L) {
      " Con los \u00edndices siempre se crea tambi\u00e9n la imagen de color verdadero."
    },
    frase_varias(masculino = TRUE)
  )
  informar(texto)
  pos <- elegir_de_lista(
    etiquetas, "\u00cdndices y combinaci\u00f3n de bandas",
    varias = TRUE, texto = texto
  )
  if (is.null(pos)) {
    return(NULL)
  }

  elegidas <- claves[pos]
  indices <- simplificar_indices(elegidas, cat = cat_lista)
  colores <- intersect(com$claves, elegidas)
  list(
    indices     = if (length(indices)) indices,
    combinacion = if (length(colores)) simplificar_combinaciones(colores)
  )
}

#' Cambiar por `"todas"` si ya están todas las combinaciones
#'
#' @param claves Nombres de combinaciones, o `"todas"`.
#'
#' @return Vector de texto.
#' @noRd
simplificar_combinaciones <- function(claves) {
  if ("todas" %in% claves || all(names(catalogo_combinaciones()) %in% claves)) {
    return("todas")
  }
  claves
}

#' Paso 5: preguntar dónde guardar los resultados
#'
#' @return Lista `list(carpeta_salida = ruta_o_NULL)`, o `NULL` si se cancela.
#' @noRd
preguntar_carpeta_salida <- function() {
  opciones <- c(
    "Junto a las im\u00e1genes",
    "Elegir otra carpeta"
  )

  pos <- elegir_de_lista(opciones, "\u00bfD\u00f3nde guardar?", varias = FALSE)
  if (is.null(pos)) {
    return(NULL)
  }
  if (pos == 1L) {
    return(list(carpeta_salida = NULL))
  }

  carpeta <- elegir_carpeta("Elige la carpeta para guardar los resultados")
  if (is.null(carpeta)) {
    return(NULL)
  }
  list(carpeta_salida = carpeta)
}

#' Calcular el argumento `lotes` a partir de la tabla completa y las elegidas
#'
#' Devuelve `NULL` si se eligieron todas; si ninguna escena no elegida comparte
#' fecha con las elegidas, devuelve las fechas ordenadas y sin repetir; en caso
#' contrario, devuelve los nombres de escena (`escena`).
#'
#' @param tabla_completa Tabla completa de escenas de la carpeta.
#' @param elegidas Subconjunto de escenas elegidas.
#'
#' @return Vector de texto o `NULL`.
#' @noRd
calcular_lotes <- function(tabla_completa, elegidas) {
  if (all(tabla_completa$escena %in% elegidas$escena)) {
    return(NULL)
  }

  no_elegidas <- tabla_completa[
    !(tabla_completa$escena %in% elegidas$escena),
    ,
    drop = FALSE
  ]
  fechas_elegidas <- format(as.Date(elegidas$fecha), "%Y-%m-%d")
  fechas_no_elegidas <- format(as.Date(no_elegidas$fecha), "%Y-%m-%d")

  if (!anyNA(fechas_elegidas) && !any(fechas_elegidas %in% fechas_no_elegidas)) {
    return(sort(unique(fechas_elegidas)))
  }

  as.character(elegidas$escena)
}

#' Construir el texto de resumen para el paso de confirmación
#'
#' @param elegido Lista con `funcion`, `args` y `tabla`.
#'
#' @return Cadena de texto multilínea con el resumen de la elección.
#' @noRd
texto_resumen_eleccion <- function(elegido) {
  tabla <- elegido$tabla
  args <- elegido$args

  n_img <- nrow(tabla)
  misiones <- paste(sort(unique(as.character(tabla$mision))), collapse = ", ")
  fechas <- sort(unique(as.Date(tabla$fecha)))

  texto_fechas <- if (length(fechas) == 1L) {
    paste0("del ", format(fechas[[1L]], "%Y-%m-%d"))
  } else {
    paste0(
      "del ", format(min(fechas), "%Y-%m-%d"),
      " al ", format(max(fechas), "%Y-%m-%d")
    )
  }

  zona_txt <- if (is.null(args$poligono)) {
    "la imagen completa"
  } else {
    args$poligono
  }

  guardar_txt <- if (is.null(args$carpeta_salida)) {
    "junto a cada imagen"
  } else {
    args$carpeta_salida
  }

  combinacion <- c(args$combinacion, elegido$color$combinacion)
  lineas <- c(
    "Esto es lo que elegiste:",
    paste0("  Im\u00e1genes: ", n_img, " (", misiones, "), ", texto_fechas),
    paste0("  Zona: ", zona_txt),
    if (!is.null(args$indices)) {
      paste0("  \u00cdndices: ", paste(args$indices, collapse = ", "))
    },
    if (!is.null(combinacion)) {
      paste0("  Combinaci\u00f3n de bandas: ", paste(combinacion, collapse = ", "))
    },
    paste0("  Guardar en: ", guardar_txt)
  )

  if (identical(elegido$funcion, "procesar_multitemp")) {
    lineas <- c(
      lineas,
      paste0(
        "  Comparaci\u00f3n: Landsat de sensores distintos",
        if (is.null(combinacion)) ", sin imagen de color"
      )
    )
  }

  if (identical(elegido$funcion, "combinar_bandas")) {
    lineas <- c(lineas, "  Solo im\u00e1genes de color, sin \u00edndices")
  }

  paste(lineas, collapse = "\n")
}

#' Paso 6: mostrar el resumen y pedir confirmación para empezar
#'
#' @param elegido Lista con `funcion`, `args` y `tabla`.
#'
#' @return Valor lógico: `TRUE` si se confirma, `FALSE` si se cancela.
#' @noRd
confirmar_eleccion <- function(elegido) {
  texto <- texto_resumen_eleccion(elegido)
  informar(texto)
  pos <- elegir_de_lista(
    c("S\u00ed, empezar", "No, cancelar"),
    "\u00bfEmpezar?",
    varias = FALSE,
    texto = texto
  )
  identical(pos, 1L)
}

#' Escapar una cadena para código de R conservando los acentos
#'
#' @param x Cadena de texto de longitud 1.
#'
#' @return Cadena entre comillas dobles lista para código de R.
#' @noRd
escapar_texto_r <- function(x) {
  x <- gsub("\\", "\\\\", x, fixed = TRUE)
  x <- gsub("\"", "\\\"", x, fixed = TRUE)
  x <- gsub("\n", "\\n", x, fixed = TRUE)
  x <- gsub("\r", "\\r", x, fixed = TRUE)
  x <- gsub("\t", "\\t", x, fixed = TRUE)
  paste0("\"", x, "\"")
}

#' Formatear el valor de un argumento para `texto_comando()`
#'
#' @param valor Valor del argumento (no `NULL`).
#'
#' @return Cadena con la representación en código de R.
#' @noRd
formatear_valor_comando <- function(valor) {
  if (is.character(valor)) {
    elementos <- vapply(valor, escapar_texto_r, character(1), USE.NAMES = FALSE)
    if (length(elementos) == 1L) {
      return(elementos)
    }
    return(paste0(
      "c(\n    ",
      paste(elementos, collapse = ",\n    "),
      "\n  )"
    ))
  }
  if (is.logical(valor) || is.numeric(valor)) {
    elementos <- as.character(valor)
    if (length(elementos) == 1L) {
      return(elementos)
    }
    return(paste0("c(", paste(elementos, collapse = ", "), ")"))
  }
  detener("No se pudo escribir el comando con ese tipo de argumento.")
}

#' Escribir la instrucción de R equivalente a lo elegido en el asistente
#'
#' Se construye directamente desde `elegido$args`, omitiendo los argumentos
#' cuyo valor es `NULL`, escapando comillas y diagonales invertidas y dejando
#' los acentos tal cual.
#'
#' Con `combinar_bandas()` se escriben también los pasos que abren las imágenes. Si
#' además de comparar fechas se pidieron colores (`elegido$color`), van después.
#'
#' @param elegido Lista devuelta por `preguntar_todo()`.
#'
#' @return Cadena de texto con la llamada en R.
#' @noRd
texto_comando <- function(elegido) {
  args <- elegido$args
  if (identical(elegido$funcion, "combinar_bandas")) {
    return(texto_comando_color(args))
  }

  mantener <- !vapply(args, is.null, logical(1))
  args <- args[mantener]

  if (length(args) == 0L) {
    return(paste0(elegido$funcion, "()"))
  }

  nombres <- names(args)
  color <- if (!is.null(elegido$color)) texto_comando_color(elegido$color)
  lineas <- vapply(seq_along(args), function(i) {
    paste0("  ", nombres[[i]], " = ", formatear_valor_comando(args[[i]]))
  }, character(1))

  paste0(
    elegido$funcion, "(\n",
    paste(lineas, collapse = ",\n"),
    "\n)",
    if (!is.null(color)) paste0("\n\n", color)
  )
}

#' Escribir los pasos para crear solo las imágenes de color
#'
#' Hace lo mismo que `crear_solo_color()`, a partir de los mismos argumentos.
#'
#' @param args Lista con `escenas`, `lotes`, `poligono`, `combinacion` y
#'   `carpeta_salida`.
#'
#' @return Cadena de texto con código de R.
#' @noRd
texto_comando_color <- function(args) {
  valor <- formatear_valor_comando
  paste(
    c(
      paste0("imagenes <- buscar_escenas(", valor(args$escenas), ")"),
      if (!is.null(args$lotes)) {
        paste0(
          "imagenes <- imagenes[imagenes$escena %in% ", valor(args$lotes), ", ]"
        )
      },
      paste0(
        "abiertas <- leer_escenas(imagenes",
        if (!is.null(args$poligono)) paste0(", poligono = ", valor(args$poligono)),
        ")"
      ),
      "combinar_bandas(",
      paste0(
        "  abiertas,\n  combinacion = ", valor(args$combinacion),
        if (!is.null(args$carpeta_salida)) {
          paste0(",\n  carpeta_salida = ", valor(args$carpeta_salida))
        }
      ),
      ")"
    ),
    collapse = "\n"
  )
}

#' Crear solo las imágenes de color, sin índices ni ajustes
#'
#' Admite imágenes de cualquier satélite, porque los colores no se comparan.
#'
#' @inheritParams texto_comando_color
#'
#' @return Lo mismo que [combinar_bandas()].
#' @noRd
crear_solo_color <- function(args) {
  imagenes <- buscar_escenas(args$escenas)
  if (!is.null(args$lotes)) {
    imagenes <- imagenes[imagenes$escena %in% args$lotes, ]
  }
  combinar_bandas(
    leer_escenas(imagenes, poligono = args$poligono),
    combinacion    = args$combinacion,
    carpeta_salida = args$carpeta_salida
  )
}

#' Hacer todas las preguntas del asistente interactivo
#'
#' Reúne los seis pasos del flujo interactivo. Si la persona cancela en
#' cualquier paso, devuelve `NULL`.
#'
#' @return Lista con `funcion` (texto), `args` (lista nombrada de argumentos
#'   conservando `poligono` y `carpeta_salida` aunque sean `NULL`) y `tabla`
#'   (imágenes elegidas), o `NULL` si se cancela. Si al comparar fechas se pidieron
#'   también combinaciones de bandas, `color` lleva los argumentos para crearlas.
#' @noRd
preguntar_todo <- function() {
  res_carpeta <- preguntar_carpeta()
  if (is.null(res_carpeta)) {
    return(NULL)
  }

  res_sel <- preguntar_imagenes_y_funcion(res_carpeta$tabla)
  if (is.null(res_sel)) {
    return(NULL)
  }

  res_pol <- preguntar_poligono()
  if (is.null(res_pol)) {
    return(NULL)
  }

  res_salida <- preguntar_carpeta_salida()
  if (is.null(res_salida)) {
    return(NULL)
  }

  armar_args <- function(que, lotes) {
    c(
      list(
        escenas  = res_carpeta$carpeta,
        poligono = res_pol$poligono
      ),
      que[!vapply(que, is.null, logical(1))],
      if (!is.null(lotes)) list(lotes = lotes),
      list(carpeta_salida = res_salida$carpeta_salida)
    )
  }
  funcion <- res_sel$funcion
  que <- res_sel$que
  lotes <- calcular_lotes(res_carpeta$tabla, res_sel$tabla)
  # Para las combinaciones solas, las imágenes se eligen por su nombre.
  args_color <- armar_args(
    list(combinacion = que$combinacion),
    if (!is.null(lotes)) as.character(res_sel$tabla$escena)
  )

  args <- switch(
    funcion,
    combinar_bandas    = args_color,
    procesar_multitemp = armar_args(list(indices = que$indices), lotes),
    armar_args(
      list(
        indices     = que$indices,
        combinacion = agregar_color_verdadero(que$combinacion)
      ),
      lotes
    )
  )

  elegido <- list(
    funcion = funcion,
    args    = args,
    tabla   = res_sel$tabla
  )
  # procesar_multitemp() no crea imágenes de color: se hacen después.
  if (identical(funcion, "procesar_multitemp") && !is.null(que$combinacion)) {
    elegido$color <- args_color
  }

  if (!confirmar_eleccion(elegido)) {
    return(NULL)
  }

  elegido
}

#' Conservar el color verdadero, que siempre acompaña a los índices
#'
#' @param combinacion Combinaciones elegidas, o `NULL`.
#'
#' @return `NULL` si basta el valor por defecto de `procesar_escenas()`; si no, las
#'   elegidas más `"color_verdadero"`.
#' @noRd
agregar_color_verdadero <- function(combinacion) {
  if (is.null(combinacion) || identical(combinacion, "color_verdadero")) {
    return(NULL)
  }
  if (identical(combinacion, "todas")) {
    return("todas")
  }
  simplificar_combinaciones(union("color_verdadero", combinacion))
}
