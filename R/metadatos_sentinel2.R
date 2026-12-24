#' Extraer elementos XML simples por nombre de etiqueta
#'
#' @param xml Cadena de texto con el contenido completo del archivo XML.
#' @param etiqueta Nombre de la etiqueta XML (sin prefijo de espacio de nombres).
#'
#' @return Vector de caracteres con las coincidencias encontradas.
#' @noRd
xml_elementos <- function(xml, etiqueta) {
  patron <- paste0(
    "<(?:[[:alnum:]_.-]+:)?", etiqueta,
    "(?=[[:space:]>])[^>]*>[[:space:]]*[^<]*[[:space:]]*",
    "</(?:[[:alnum:]_.-]+:)?", etiqueta, "[[:space:]]*>"
  )
  regmatches(xml, gregexpr(patron, xml, perl = TRUE))[[1]]
}

#' Extraer el texto interior de un elemento XML simple
#'
#' @param elemento Cadena con una etiqueta XML de apertura y cierre.
#' @return Texto contenido sin espacios al principio ni al final.
#' @noRd
xml_texto <- function(elemento) {
  trimws(sub("^.*?>[[:space:]]*([^<]*?)[[:space:]]*</.*$", "\\1", elemento, perl = TRUE))
}

#' Obtener el valor único de una etiqueta XML
#'
#' @param xml Cadena de texto con el contenido completo del archivo XML.
#' @param etiqueta Nombre de la etiqueta XML.
#'
#' @return Valor de texto si existe una única coincidencia no vacía; `NA_character_`
#'   en caso contrario.
#' @noRd
xml_valor <- function(xml, etiqueta) {
  elementos <- xml_elementos(xml, etiqueta)
  if (length(elementos) != 1L) {
    return(NA_character_)
  }
  texto <- xml_texto(elementos)
  if (nzchar(texto)) texto else NA_character_
}

#' Extraer el código de tesela Sentinel-2 (formato T99XXX)
#'
#' @param texto Cadena de texto donde buscar la tesela.
#' @return Código de tesela en mayúsculas o `NA_character_`.
#' @noRd
extraer_tesela_s2 <- function(texto) {
  if (is.na(texto) || !nzchar(texto)) {
    return(NA_character_)
  }
  coincidencia <- regmatches(texto, regexpr("T[0-9]{2}[A-Z]{3}", toupper(texto)))
  if (length(coincidencia) > 0L && nzchar(coincidencia[1])) {
    coincidencia[1]
  } else {
    NA_character_
  }
}

#' Leer un archivo XML dentro de un `.zip` sin descomprimirlo en disco
#'
#' @param ruta_zip Ruta completa al archivo `.zip`.
#' @param xml_interno Ruta interna del archivo XML dentro del `.zip`.
#'
#' @return Cadena de texto con el XML completo o `NULL` si falla la lectura.
#' @noRd
leer_xml_en_zip <- function(ruta_zip, xml_interno) {
  con <- tryCatch(unz(ruta_zip, xml_interno), error = function(e) NULL)
  if (is.null(con)) {
    return(NULL)
  }
  on.exit(try(close(con), silent = TRUE), add = TRUE)

  lineas <- tryCatch(
    readLines(con, warn = FALSE, encoding = "UTF-8"),
    error = function(e) NULL
  )
  if (is.null(lineas) || !length(lineas)) {
    return(NULL)
  }
  paste(lineas, collapse = "\n")
}

#' Inspeccionar el contenido de un `MTD_MSIL2A.xml` de Sentinel-2
#'
#' Valida que el producto sea Sentinel-2 Level-2A y extrae fecha, misión,
#' identificador y tesela sin exigir todavía parámetros radiométricos
#' (`BOA_QUANTIFICATION_VALUE` o `BOA_ADD_OFFSET`).
#'
#' @param xml Texto completo del archivo XML.
#' @param formato `"carpeta"` o `"zip"`.
#' @param ruta_entrada Ruta a la carpeta de la escena o al archivo `.zip`.
#' @param nombre_visible Nombre amigable para los avisos al usuario.
#' @param internos_zip Vector de entradas internas cuando `formato == "zip"`.
#'
#' @return Lista con los metadatos de la escena o `NULL` si se omitió con aviso.
#' @noRd
inspeccionar_xml_s2 <- function(xml, formato, ruta_entrada, nombre_visible,
                                internos_zip = NULL) {
  nivel <- xml_valor(xml, "PROCESSING_LEVEL")
  if (is.na(nivel) || !grepl("2A", nivel, ignore.case = TRUE)) {
    if (!is.na(nivel) && grepl("1C", nivel, ignore.case = TRUE)) {
      avisar(
        "Se omiti\u00f3 ", nombre_visible,
        " porque es un producto Sentinel-2 Level-1C (sin correcci\u00f3n atmosf\u00e9rica). ",
        "Descarga el producto Level-2A."
      )
    } else {
      avisar(
        "Se omiti\u00f3 ", nombre_visible,
        " porque sus metadatos no corresponden a un producto Sentinel-2 Level-2A."
      )
    }
    return(NULL)
  }

  fecha_txt <- xml_valor(xml, "PRODUCT_START_TIME")
  if (is.na(fecha_txt)) {
    fecha_txt <- xml_valor(xml, "SENSING_START")
  }
  fecha <- if (!is.na(fecha_txt)) {
    suppressWarnings(as.Date(substr(fecha_txt, 1, 10), format = "%Y-%m-%d"))
  } else {
    as.Date(NA)
  }

  producto_raw <- xml_valor(xml, "PRODUCT_URI")
  if (is.na(producto_raw)) {
    producto_raw <- xml_valor(xml, "PRODUCT_URI_2A")
  }
  producto <- if (!is.na(producto_raw)) {
    sub("[.](SAFE|zip|ZIP)$", "", trimws(producto_raw))
  } else {
    NA_character_
  }
  if (is.na(producto) || !nzchar(producto)) {
    producto <- sub("[.](SAFE|zip|ZIP)$", "", basename(ruta_entrada))
  }

  nave <- xml_valor(xml, "SPACECRAFT_NAME")
  mision <- if (!is.na(nave)) {
    sub("^SENTINEL-", "S", toupper(trimws(nave)))
  } else {
    NA_character_
  }
  if (is.na(mision) || !nzchar(mision)) {
    mision <- substr(toupper(producto), 1, 3)
  }

  if (is.na(fecha) || !grepl("^S2[A-D]$", mision)) {
    avisar(
      "Se omiti\u00f3 ", nombre_visible,
      " porque no se pudo leer la fecha o el sat\u00e9lite en sus metadatos."
    )
    return(NULL)
  }

  tesela <- extraer_tesela_s2(producto)
  if (is.na(tesela)) {
    granulo_nombre <- NA_character_
    if (formato == "carpeta") {
      dir_gran <- file.path(ruta_entrada, "GRANULE")
      if (dir.exists(dir_gran)) {
        granulos <- list.dirs(dir_gran, recursive = FALSE, full.names = FALSE)
        if (length(granulos) >= 1L) {
          granulo_nombre <- granulos[1]
        }
      }
    } else if (!is.null(internos_zip)) {
      coinc <- regmatches(internos_zip, regexpr("GRANULE/[^/]+", internos_zip))
      coinc <- unique(sub("^GRANULE/", "", coinc[nzchar(coinc)]))
      if (length(coinc) >= 1L) {
        granulo_nombre <- coinc[1]
      }
    }
    if (!is.na(granulo_nombre)) {
      tesela <- extraer_tesela_s2(granulo_nombre)
    }
  }
  if (is.na(tesela)) {
    avisar(
      "No se pudo determinar la zona (tesela) en ", nombre_visible,
      ". La escena se conserva con zona NA."
    )
  }

  list(
    fecha     = fecha,
    mision    = mision,
    grupo     = "S2",
    zona      = tesela,
    escena    = producto,
    formato   = formato,
    prioridad = if (formato == "carpeta") 1L else 2L,
    ruta      = normalizePath(ruta_entrada, winslash = "/", mustWork = FALSE)
  )
}

#' Inspeccionar una escena Sentinel-2 descomprimida a partir de `MTD_MSIL2A.xml`
#'
#' @param ruta_xml Ruta completa al archivo `MTD_MSIL2A.xml`.
#' @return Lista con metadatos de la escena o `NULL` si se omitió.
#' @noRd
inspeccionar_carpeta_s2 <- function(ruta_xml) {
  nombre_visible <- paste0(basename(dirname(ruta_xml)), "/", basename(ruta_xml))
  lineas <- tryCatch(
    readLines(ruta_xml, warn = FALSE, encoding = "UTF-8"),
    error = function(e) NULL
  )
  if (is.null(lineas) || !length(lineas)) {
    avisar(
      "Se omiti\u00f3 el archivo da\u00f1ado o ilegible ", nombre_visible,
      ". Revisa que la descarga est\u00e9 completa."
    )
    return(NULL)
  }

  inspeccionar_xml_s2(
    xml            = paste(lineas, collapse = "\n"),
    formato        = "carpeta",
    ruta_entrada   = dirname(ruta_xml),
    nombre_visible = nombre_visible
  )
}

#' Inspeccionar un archivo `.zip` buscando escenas Sentinel-2 Level-2A
#'
#' @param ruta_zip Ruta completa al archivo `.zip`.
#' @param indice Número actual dentro del total de comprimidos, o `NULL`.
#' @param total Total de archivos comprimidos a revisar, o `NULL`.
#' @return Lista de candidatos válidos (puede estar vacía).
#' @noRd
inspeccionar_zip_s2 <- function(ruta_zip, indice = NULL, total = NULL) {
  nombre <- basename(ruta_zip)
  informar_avance_comprimido(
    nombre = nombre,
    indice = indice,
    total  = total,
    es_gz  = FALSE
  )
  info <- tryCatch(
    suppressWarnings(utils::unzip(ruta_zip, list = TRUE)),
    error = function(e) NULL
  )
  if (is.null(info) || !is.data.frame(info) || !nrow(info)) {
    avisar(
      "Se omiti\u00f3 el archivo da\u00f1ado o incompleto ", nombre,
      ". Revisa que el archivo .zip est\u00e9 completo."
    )
    return(list())
  }

  internos <- info$Name
  xmls_2a <- internos[grepl("(^|/)MTD_MSIL2A[.]xml$", internos, ignore.case = TRUE)]
  tiene_1c <- any(grepl("(^|/)MTD_MSIL1C[.]xml$", internos, ignore.case = TRUE))

  if (tiene_1c && !length(xmls_2a)) {
    avisar(
      "Se omiti\u00f3 ", nombre,
      " porque es un producto Sentinel-2 Level-1C (sin correcci\u00f3n atmosf\u00e9rica). ",
      "Descarga el producto Level-2A."
    )
    return(list())
  }

  if (!length(xmls_2a)) {
    return(list())
  }

  candidatos <- list()
  for (x_in in xmls_2a) {
    xml_txt <- leer_xml_en_zip(ruta_zip, x_in)
    if (is.null(xml_txt)) {
      avisar(
        "Se omiti\u00f3 el archivo da\u00f1ado o incompleto ", nombre,
        ". No se pudo leer MTD_MSIL2A.xml dentro del .zip."
      )
      next
    }
    cand <- inspeccionar_xml_s2(
      xml            = xml_txt,
      formato        = "zip",
      ruta_entrada   = ruta_zip,
      nombre_visible = nombre,
      internos_zip   = internos
    )
    if (!is.null(cand)) {
      candidatos[[length(candidatos) + 1L]] <- cand
    }
  }

  candidatos
}
