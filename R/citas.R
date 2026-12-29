#' Año, versión y cita del paquete
#'
#' El año se cambia aquí y en `inst/CITATION` con cada versión publicada.
#'
#' @return Lista con `anio`, `version` y `cita`.
#' @noRd
datos_paquete_cita <- function() {
  anio <- "2026"
  version <- as.character(utils::packageVersion("Respectrales"))
  list(
    anio    = anio,
    version = version,
    cita    = paste0(
      "Gamez Nu\u00f1ez, E. J. (", anio, "). Respectrales: \u00edndices espectrales y ",
      "composiciones de color con Sentinel-2 y Landsat (versi\u00f3n ", version,
      ") [Paquete de R]. Zenodo. https://doi.org/10.5281/zenodo.25734877"
    )
  )
}

#' Citas de R y de terra con la versión instalada
#'
#' @noRd
programas_para_citar <- function() {
  c(
    paste0(
      "R Core Team (", R.version$year, "). R: A Language and Environment for ",
      "Statistical Computing (versi\u00f3n ", as.character(getRversion()),
      "). R Foundation for Statistical Computing. https://www.R-project.org/"
    ),
    paste0(
      "Hijmans, R. J. terra: Spatial Data Analysis (versi\u00f3n ",
      as.character(utils::packageVersion("terra")),
      ") [Paquete de R]. https://CRAN.R-project.org/package=terra"
    )
  )
}

#' Cita oficial de un producto Landsat Collection 2 Level-2
#'
#' @param mision `"L4"`, `"L5"`, `"L7"`, `"L8"` o `"L9"`.
#' @noRd
cita_landsat <- function(mision) {
  producto <- switch(mision,
    L4 = ,
    L5 = c("Landsat 4-5 Thematic Mapper", "10.5066/P9IAXOVV"),
    L7 = c("Landsat 7 Enhanced Thematic Mapper Plus", "10.5066/P9C7I13B"),
    L8 = ,
    L9 = c(
      "Landsat 8-9 Operational Land Imager / Thermal Infrared Sensor",
      "10.5066/P9OGBGM6"
    )
  )
  paste0(
    "Earth Resources Observation and Science (EROS) Center. (2020). ", producto[1L],
    " Level-2, Collection 2 [dataset]. U.S. Geological Survey. https://doi.org/",
    producto[2L]
  )
}

#' Citas de Sentinel-2 L2A según la línea base
#'
#' El DOI es de la Colección 1, que la ESA define desde la línea base 05.00.
#'
#' @param linea_base Texto como `"05.11"` o `NA`, uno por escena.
#' @param anios Año de cada escena.
#' @return Vector de una o más citas.
#' @noRd
cita_sentinel2 <- function(linea_base, anios) {
  num <- suppressWarnings(as.numeric(linea_base))
  coleccion1 <- !is.na(num) & num >= 5
  citas <- character(0)
  if (any(coleccion1)) {
    citas <- paste0(
      "Copernicus Sentinel-2 (processed by ESA), 2021, MSI Level-2A BOA ",
      "Reflectance Product. Collection 1. European Space Agency. ",
      "https://doi.org/10.5270/S2_-znk9xsj"
    )
  }
  if (any(!coleccion1)) {
    lineas <- sort(unique(linea_base[!coleccion1 & !is.na(num)]))
    citas <- c(citas, paste0(
      "Copernicus Sentinel-2 (processed by ESA), ",
      paste(sort(unique(anios[!coleccion1])), collapse = ", "),
      ", MSI Level-2A BOA Reflectance Product",
      if (length(lineas)) paste0(", processing baseline ", paste(lineas, collapse = ", ")),
      ". European Space Agency."
    ))
  }
  citas
}

#' Tabla de misiones para `citar_datos()` sin escenas
#'
#' @noRd
tabla_citas_general <- function() {
  data.frame(
    escena     = NA_character_,
    mision     = c("L4", "L5", "L7", "L8", "L9", "S2"),
    fecha      = as.Date(NA),
    zona       = NA_character_,
    linea_base = c(rep(NA_character_, 5L), "05.00"),
    stringsAsFactors = FALSE
  )
}

#' Línea base a partir del nombre de una escena Sentinel-2
#'
#' `"..._N0511_..."` es la línea base 05.11.
#'
#' @noRd
linea_base_de_nombre <- function(escena) {
  hay <- grepl("_N[0-9]{4}_", escena)
  ifelse(hay, sub("^.*_N([0-9]{2})([0-9]{2})_.*$", "\\1.\\2", escena), NA_character_)
}

#' Extraer de cualquier objeto del paquete los datos necesarios para citar
#'
#' No abre imágenes ni usa los `SpatRaster`, para que sirva en otra sesión.
#'
#' @return `data.frame` con `escena`, `mision`, `fecha`, `zona` y `linea_base`,
#'   ordenado por fecha y sin escenas repetidas.
#' @noRd
tabla_para_citar <- function(escenas) {
  no_sirve <- function() {
    detener(
      "No entend\u00ed el objeto entregado en 'escenas'.",
      "citar_datos() acepta la tabla de buscar_escenas() o el resultado de leer_escenas(), calcular_indices() o combinar_bandas()."
    )
  }
  incompleto <- function() {
    detener(
      "A las escenas les falta el nombre, la misi\u00f3n o la fecha.",
      "Vuelve a usar buscar_escenas() o leer_escenas() y pasa ese resultado a citar_datos()."
    )
  }

  if (is.character(escenas)) {
    detener(
      "Pasaste una ruta o texto en 'escenas'.",
      "Primero usa buscar_escenas() con esa carpeta y pasa la tabla a citar_datos()."
    )
  }

  if (is.data.frame(escenas)) {
    if (!all(c("escena", "mision", "fecha") %in% names(escenas))) {
      incompleto()
    }
    if (!nrow(escenas)) {
      detener(
        "La tabla de 'escenas' est\u00e1 vac\u00eda (0 filas).",
        "Revisa la carpeta o los filtros usados en buscar_escenas()."
      )
    }
    tabla <- data.frame(
      escena     = as.character(escenas$escena),
      mision     = as.character(escenas$mision),
      fecha      = as.Date(as.character(escenas$fecha), format = "%Y-%m-%d"),
      zona       = if (is.null(escenas$zona)) NA_character_ else as.character(escenas$zona),
      linea_base = NA_character_,
      stringsAsFactors = FALSE
    )
  } else {
    elementos <- elementos_para_citar(escenas)
    if (is.null(elementos)) {
      no_sirve()
    }
    filas <- lapply(elementos, function(e) {
      m <- e$meta
      uno <- function(campo) {
        v <- as.character(m[[campo]])
        if (length(v) == 1L) v else NA_character_
      }
      data.frame(
        escena     = uno("escena"),
        mision     = uno("mision"),
        fecha      = as.Date(uno("fecha"), format = "%Y-%m-%d"),
        zona       = uno("zona"),
        linea_base = uno("linea_base"),
        stringsAsFactors = FALSE
      )
    })
    tabla <- do.call(rbind, unname(filas))
  }

  validas <- !is.na(tabla$escena) & nzchar(tabla$escena) & !is.na(tabla$fecha) &
    grepl("^(L[45789]|S2[A-Z]?)$", tabla$mision)
  if (!all(validas)) {
    incompleto()
  }

  es_s2 <- startsWith(tabla$mision, "S2")
  falta <- es_s2 & is.na(tabla$linea_base)
  tabla$linea_base[falta] <- linea_base_de_nombre(tabla$escena[falta])

  tabla <- tabla[!duplicated(tabla$escena), , drop = FALSE]
  tabla <- tabla[order(tabla$fecha, tabla$escena), , drop = FALSE]
  rownames(tabla) <- NULL
  tabla
}

#' Separar un objeto del paquete en sus escenas
#'
#' @return Lista de elementos con `meta`, o `NULL` si el objeto no sirve.
#' @noRd
elementos_para_citar <- function(escenas) {
  if (inherits(escenas, c("escena", "indices_escena", "composiciones_escena"))) {
    escenas <- list(escenas)
  }
  if (!is.list(escenas) || !length(escenas)) {
    return(NULL)
  }
  escenas <- unclass(escenas)
  sirven <- vapply(escenas, function(e) is.list(e) && is.list(e$meta), logical(1))
  if (all(sirven)) escenas else NULL
}

#' Índices calculados en el objeto, en el orden del catálogo
#'
#' @noRd
indices_para_citar <- function(escenas) {
  if (is.data.frame(escenas)) {
    return(character(0))
  }
  usados <- unlist(lapply(
    elementos_para_citar(escenas), function(e) e$meta$calculo$indices
  ))
  intersect(names(catalogo_indices()), usados)
}

#' Referencia bibliográfica del método de armonización de Landsat 7
#'
#' @noRd
cita_armonizacion <- function(metodo) {
  switch(
    metodo,
    jensen2026 = paste0(
      "Jensen, E. R., Brooks, A. C., Albano, C. M., McGwire, K. C., Morton, C., ",
      "Arab, S., Crawford, C. J., & Huntington, J. L. (2026). Cross-sensor differences ",
      "in Landsat Collection 2 spectral vegetation indices alter environmental inference. ",
      "Environmental Research Letters, 21, 234033. https://doi.org/10.1088/1748-9326/aec6b3. ",
      "Coeficientes: https://landsat-harmonization.earth (CC BY 4.0)"
    ),
    roy2016 = paste0(
      "Roy, D. P., Kovalskyy, V., Zhang, H. K., Vermote, E. F., Yan, L., Kumar, S. S., ",
      "& Egorov, A. (2016). Characterization of Landsat-7 to Landsat-8 reflective ",
      "wavelength and normalized difference vegetation index continuity. Remote Sensing ",
      "of Environment, 185, 57\u201370. https://doi.org/10.1016/j.rse.2015.12.024"
    ),
    character(0)
  )
}

#' Citas de armonización cuando al menos un índice fue ajustado
#'
#' @noRd
armonizacion_para_citar <- function(escenas) {
  if (is.data.frame(escenas)) {
    return(character(0))
  }
  elementos <- elementos_para_citar(escenas)
  if (is.null(elementos)) {
    return(character(0))
  }
  metodos <- unlist(lapply(elementos, function(e) {
    armo <- e$meta$calculo$armonizacion
    if (!is.null(armo) && is.data.frame(armo$plan) && isTRUE(any(armo$plan$armonizado))) {
      as.character(armo$metodo)
    } else {
      character(0)
    }
  }), use.names = FALSE)
  unlist(lapply(unique(metodos), cita_armonizacion), use.names = FALSE)
}

#' Armar cita, atribución y crédito de cada misión
#'
#' Todas las unidades de Sentinel-2 van juntas.
#'
#' @return Lista con un elemento por misión: `cita`, `atribucion` y `credito`.
#' @noRd
agrupar_para_citar <- function(tabla) {
  clave <- ifelse(startsWith(tabla$mision, "S2"), "S2", tabla$mision)
  lapply(sort(unique(clave)), function(k) {
    parte <- tabla[clave == k, , drop = FALSE]
    fechas <- sort(unique(parte$fecha))
    if (length(fechas)) {
      anios <- format(parte$fecha, "%Y")
      anios_txt <- paste(sort(unique(anios)), collapse = ", ")
      fechas_txt <- if (length(fechas) <= 3L) {
        paste(format(fechas, "%Y-%m-%d"), collapse = ", ")
      } else {
        paste0(
          format(fechas[1L], "%Y-%m-%d"), " a ",
          format(fechas[length(fechas)], "%Y-%m-%d"), " (", nrow(parte), " im\u00e1genes)"
        )
      }
    } else {
      anios <- anios_txt <- "AAAA"
      fechas_txt <- "AAAA-MM-DD"
    }

    if (k == "S2") {
      list(
        cita       = cita_sentinel2(parte$linea_base, anios),
        atribucion = paste0("Contiene datos modificados de Copernicus Sentinel-2 (", anios_txt, ")"),
        credito    = paste0("Copernicus Sentinel-2 L2A (ESA), ", fechas_txt)
      )
    } else {
      num <- substr(k, 2L, 2L)
      list(
        cita       = cita_landsat(k),
        atribucion = paste0(
          "Datos Landsat ", num, " Collection 2 Level-2 cortes\u00eda del U.S. Geological Survey (USGS), ",
          anios_txt
        ),
        credito    = paste0("Landsat ", num, " C2 L2 SR (USGS), ", fechas_txt)
      )
    }
  })
}

#' Texto completo de las citas, por renglones
#'
#' @param x Lista con los elementos de `citar_datos()`, sin `texto`.
#' @param general `TRUE` si no se indicaron escenas.
#' @noRd
texto_de_citas <- function(x, general) {
  con_sangria <- function(v) paste0("   ", v)
  lineas <- c(
    "C\u00d3MO CITAR ESTOS DATOS Y ESTE PROCESAMIENTO",
    "",
    if (general) {
      c(
        "Estas son las citas de todos los productos. Usa solo las de tus im\u00e1genes y cambia AAAA por",
        "el a\u00f1o de la imagen. Para obtenerlas ya completas: citar_datos(tus_escenas)",
        ""
      )
    },
    "a) Cita de las im\u00e1genes:",
    con_sangria(x$datos)
  )

  if (nrow(x$escenas)) {
    es_s2 <- startsWith(x$escenas$mision, "S2")
    detalle <- ifelse(
      es_s2 & !is.na(x$escenas$linea_base),
      paste0(", l\u00ednea base ", x$escenas$linea_base), ""
    )
    lineas <- c(
      lineas, "",
      if (nrow(x$escenas) == 1L) "   Imagen usada:" else "   Im\u00e1genes usadas:",
      paste0("   - ", x$escenas$escena, " (", format(x$escenas$fecha, "%Y-%m-%d"), detalle, ")")
    )
    num <- suppressWarnings(as.numeric(x$escenas$linea_base))
    if (any(es_s2 & (is.na(num) | num < 5))) {
      lineas <- c(
        lineas, "",
        "   Nota: el DOI de Sentinel-2 es de la Colecci\u00f3n 1, que empieza en la l\u00ednea base 05.00.",
        "   Las im\u00e1genes con una l\u00ednea base anterior o desconocida se citan sin DOI."
      )
    }
  }

  lineas <- c(
    lineas, "",
    "b) Atribuci\u00f3n obligatoria en mapas y figuras:",
    con_sangria(paste0("\"", x$atribucion, "\"")),
    "",
    "c) Cita del paquete:",
    con_sangria(x$paquete),
    if (!general) {
      c("", "d) L\u00ednea de cr\u00e9dito sugerida para el pie del mapa:", con_sangria(paste0("\"", x$credito, "\"")))
    },
    "",
    paste0(if (general) "d" else "e", ") Programas utilizados:"),
    con_sangria(x$programas)
  )

  if (length(x$indices)) {
    lineas <- c(lineas, "", "f) Referencias de los \u00edndices calculados:", con_sangria(unname(x$indices)))
  } else if (general) {
    lineas <- c(lineas, "", "Las referencias de los \u00edndices est\u00e1n en indices()$referencia")
  }
  if (length(x$armonizacion)) {
    lineas <- c(
      lineas, "",
      "g) Ajuste de Landsat 7 hacia Landsat 8 y 9:",
      con_sangria(unname(x$armonizacion))
    )
  }
  lineas
}
