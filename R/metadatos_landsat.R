#' Leer campos de un archivo MTL de Landsat respetando sus grupos
#'
#' Interpreta las líneas de un archivo `*_MTL.txt` manteniendo una pila de
#' bloques `GROUP` / `END_GROUP`, para distinguir campos con el mismo nombre
#' que aparecen en distintos grupos (por ejemplo `PRODUCT_CONTENTS` y
#' `LEVEL1_PROCESSING_RECORD`).
#'
#' @param lineas Vector de caracteres con las líneas del archivo MTL.
#'
#' @return Función `function(g, k, obligatorio = TRUE)` que devuelve el valor
#'   de la clave `k` dentro del grupo `g`.
#' @noRd
leer_mtl_lineas <- function(lineas) {
  l <- trimws(lineas)
  l <- l[grepl("=", l, fixed = TRUE)]
  clave <- trimws(sub("=.*$", "", l))
  valor <- gsub('^"|"$', "", trimws(sub("^[^=]*=", "", l)))
  grupo <- character(length(l))
  pila <- character(0)

  for (i in seq_along(l)) {
    if (clave[i] == "GROUP") {
      pila <- c(pila, valor[i])
    }
    if (clave[i] == "END_GROUP" && length(pila) > 0L) {
      pila <- pila[-length(pila)]
    }
    grupo[i] <- if (length(pila) > 0L) pila[length(pila)] else ""
  }

  function(g, k, obligatorio = TRUE) {
    v <- valor[grupo == g & clave == k]
    if (!length(v) && !obligatorio) {
      return(NA_character_)
    }
    if (length(v) != 1L || !nzchar(v)) {
      detener(
        paste0("El archivo MTL no tiene un valor \u00fanico para ", g, "/", k, "."),
        "Usa el archivo _MTL.txt original de la descarga, sin editar."
      )
    }
    v
  }
}

#' Indicar si una ruta corresponde a un archivo tar comprimido con gzip
#'
#' @param ruta Vector de rutas o nombres de archivo.
#' @return Vector lógico.
#' @noRd
es_tar_gz <- function(ruta) {
  grepl("[.](tar[.]gz|tgz)$", ruta, ignore.case = TRUE)
}

#' Indicar si una ruta corresponde a un archivo tar de Landsat
#'
#' @param ruta Vector de rutas o nombres de archivo.
#' @return Vector lógico.
#' @noRd
es_tar_landsat <- function(ruta) {
  grepl("[.](tar|tar[.]gz|tgz)$", ruta, ignore.case = TRUE)
}

#' Inspeccionar las líneas de un MTL y validar que sea Landsat C2 Level-2
#'
#' @param lineas_mtl Vector de caracteres con el contenido del `*_MTL.txt`.
#' @param formato Uno de `"carpeta"`, `"tar"` o `"tar.gz"`.
#' @param ruta_entrada Ruta a la carpeta de la escena o al archivo comprimido.
#' @param nombre_visible Nombre amigable para los avisos al usuario.
#'
#' @return Lista con los metadatos de la escena o `NULL` si se omitió con aviso.
#' @noRd
inspeccionar_mtl_landsat <- function(lineas_mtl, formato, ruta_entrada,
                                     nombre_visible) {
  valor <- leer_mtl_lineas(lineas_mtl)
  leer_campo <- function(g, k) {
    tryCatch(
      valor(g, k, obligatorio = FALSE),
      error = function(e) NA_character_
    )
  }

  nivel <- leer_campo("PRODUCT_CONTENTS", "PROCESSING_LEVEL")
  coleccion_txt <- leer_campo("PRODUCT_CONTENTS", "COLLECTION_NUMBER")

  if (is.na(nivel) || is.na(coleccion_txt)) {
    col_c1 <- suppressWarnings(as.integer(
      leer_campo("PRODUCT_METADATA", "COLLECTION_NUMBER")
    ))
    tipo_c1 <- leer_campo("PRODUCT_METADATA", "DATA_TYPE")
    if (identical(col_c1, 1L)) {
      avisar(
        "Se omiti\u00f3 ", nombre_visible,
        " porque es Collection 1 y no Collection 2 Level-2. ",
        "Descarga productos Landsat Collection 2 Level-2 (L2SP o L2SR)."
      )
      return(NULL)
    }
    if (!is.na(tipo_c1) && grepl("^L1", tipo_c1, ignore.case = TRUE)) {
      avisar(
        "Se omiti\u00f3 ", nombre_visible,
        " porque es un producto ", tipo_c1, " y no Level-2. ",
        "Descarga productos Landsat Collection 2 Level-2 (L2SP o L2SR)."
      )
      return(NULL)
    }
    avisar(
      "Se omiti\u00f3 ", nombre_visible,
      " porque su archivo MTL est\u00e1 incompleto o no corresponde a Landsat Collection 2 Level-2."
    )
    return(NULL)
  }

  coleccion <- suppressWarnings(as.integer(coleccion_txt))
  if (!identical(coleccion, 2L)) {
    avisar(
      "Se omiti\u00f3 ", nombre_visible,
      " porque es Collection ", coleccion_txt, " y no Collection 2. ",
      "Descarga productos Landsat Collection 2 Level-2 (L2SP o L2SR)."
    )
    return(NULL)
  }

  if (!(nivel %in% c("L2SP", "L2SR"))) {
    avisar(
      "Se omiti\u00f3 ", nombre_visible,
      " porque es un producto ", nivel, " y no Level-2. ",
      "Descarga productos Landsat Collection 2 Level-2 (L2SP o L2SR)."
    )
    return(NULL)
  }

  nave <- leer_campo("IMAGE_ATTRIBUTES", "SPACECRAFT_ID")
  sensor_mtl <- leer_campo("IMAGE_ATTRIBUTES", "SENSOR_ID")
  fecha_txt <- leer_campo("IMAGE_ATTRIBUTES", "DATE_ACQUIRED")
  producto <- leer_campo("PRODUCT_CONTENTS", "LANDSAT_PRODUCT_ID")

  if (anyNA(c(nave, sensor_mtl, fecha_txt, producto))) {
    avisar(
      "Se omiti\u00f3 ", nombre_visible,
      " porque faltan campos obligatorios en su archivo MTL."
    )
    return(NULL)
  }

  mision_num <- suppressWarnings(
    as.integer(sub("^LANDSAT_", "", toupper(trimws(nave))))
  )
  sensor_limpio <- toupper(trimws(sensor_mtl))
  mapa_grupo <- c(
    TM = "TM",
    ETM = "ETM",
    "ETM+" = "ETM",
    OLI = "OLI",
    OLI_TIRS = "OLI",
    "OLI-2" = "OLI",
    OLI_2 = "OLI"
  )
  grupo <- unname(mapa_grupo[sensor_limpio])

  combinacion_valida <- isTRUE(
    (mision_num %in% 4:5 && identical(grupo, "TM")) ||
      (identical(mision_num, 7L) && identical(grupo, "ETM")) ||
      (mision_num %in% 8:9 && identical(grupo, "OLI"))
  )
  if (!combinacion_valida) {
    avisar(
      "Se omiti\u00f3 ", nombre_visible,
      " porque su misi\u00f3n o sensor (", trimws(nave), " / ", sensor_limpio,
      ") no es compatible. Usa Landsat 4, 5, 7, 8 o 9 Collection 2 Level-2."
    )
    return(NULL)
  }

  fecha_limpia <- trimws(fecha_txt)
  fecha <- if (grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", fecha_limpia)) {
    suppressWarnings(as.Date(fecha_limpia, format = "%Y-%m-%d"))
  } else {
    as.Date(NA)
  }
  if (is.na(fecha) || !identical(format(fecha, "%Y-%m-%d"), fecha_limpia)) {
    avisar(
      "Se omiti\u00f3 ", nombre_visible,
      " porque la fecha de adquisici\u00f3n en el MTL no es v\u00e1lida."
    )
    return(NULL)
  }

  producto <- trimws(producto)
  wrs_path <- suppressWarnings(as.integer(
    leer_campo("IMAGE_ATTRIBUTES", "WRS_PATH")
  ))
  wrs_row <- suppressWarnings(as.integer(
    leer_campo("IMAGE_ATTRIBUTES", "WRS_ROW")
  ))

  zona <- if (is.finite(wrs_path) && is.finite(wrs_row)) {
    sprintf("%03d%03d", wrs_path, wrs_row)
  } else {
    piezas <- strsplit(producto, "_", fixed = TRUE)[[1]]
    if (length(piezas) >= 3L && grepl("^[0-9]{6}$", piezas[3])) {
      piezas[3]
    } else {
      avisar(
        "No se pudo determinar la zona (path/row) en ", nombre_visible,
        ". La escena se conserva con zona NA."
      )
      NA_character_
    }
  }

  prioridad <- switch(formato, carpeta = 1L, tar = 2L, "tar.gz" = 3L, 4L)

  list(
    fecha     = fecha,
    mision    = paste0("L", mision_num),
    grupo     = grupo,
    zona      = zona,
    escena    = producto,
    formato   = formato,
    prioridad = prioridad,
    ruta      = normalizePath(ruta_entrada, winslash = "/", mustWork = FALSE)
  )
}

#' Inspeccionar una escena Landsat descomprimida a partir de su archivo MTL
#'
#' @param ruta_mtl Ruta completa al archivo `*_MTL.txt`.
#' @return Lista con metadatos de la escena o `NULL` si se omitió.
#' @noRd
inspeccionar_carpeta_landsat <- function(ruta_mtl) {
  lineas <- tryCatch(
    readLines(ruta_mtl, warn = FALSE, encoding = "UTF-8"),
    error = function(e) NULL
  )
  if (is.null(lineas) || !length(lineas)) {
    avisar(
      "Se omiti\u00f3 el archivo da\u00f1ado o ilegible ", basename(ruta_mtl),
      ". Revisa que la descarga est\u00e9 completa."
    )
    return(NULL)
  }

  inspeccionar_mtl_landsat(
    lineas_mtl     = lineas,
    formato        = "carpeta",
    ruta_entrada   = dirname(ruta_mtl),
    nombre_visible = basename(ruta_mtl)
  )
}

#' Inspeccionar un archivo `.tar`, `.tar.gz` o `.tgz` buscando escenas Landsat
#'
#' Lista el contenido una sola vez usando el motor interno de R y extrae
#' únicamente el archivo `*_MTL.txt` a una carpeta temporal que se borra al
#' salir.
#'
#' @param ruta_tar Ruta completa al archivo `.tar`, `.tar.gz` o `.tgz`.
#' @param indice Número actual dentro del lote de archivos comprimidos, o `NULL`.
#' @param total Total de archivos comprimidos a revisar, o `NULL`.
#' @return Lista de candidatos válidos (puede estar vacía).
#' @noRd
inspeccionar_tar_landsat <- function(ruta_tar, indice = NULL, total = NULL) {
  es_gz <- es_tar_gz(ruta_tar)
  nombre <- basename(ruta_tar)

  prefijo <- if (!is.null(indice) && !is.null(total)) {
    paste0("Leyendo ", indice, " de ", total, ": ", nombre)
  } else {
    paste0("Leyendo ", nombre)
  }
  if (es_gz) {
    informar(prefijo, " (archivo comprimido, puede tardar m\u00e1s)...")
  } else {
    informar(prefijo)
  }

  internos <- tryCatch(
    suppressWarnings(utils::untar(ruta_tar, list = TRUE, tar = "internal")),
    error = function(e) NULL
  )
  if (is.null(internos) || !is.character(internos)) {
    avisar(
      "Se omiti\u00f3 el archivo da\u00f1ado o incompleto ", nombre,
      ". Revisa que la descarga est\u00e9 completa."
    )
    return(list())
  }

  internos_limpios <- sub("^[.]/+", "", internos)
  idx_mtl <- which(grepl("_MTL[.]txt$", internos_limpios, ignore.case = TRUE))
  if (!length(idx_mtl)) {
    return(list())
  }

  mtls_raw <- internos[idx_mtl]
  mtls_limpios <- internos_limpios[idx_mtl]

  dir_tmp <- tempfile("respectrales_mtl_")
  dir.create(dir_tmp, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(dir_tmp, recursive = TRUE, force = TRUE), add = TRUE)

  estado <- tryCatch(
    suppressWarnings(
      utils::untar(ruta_tar, files = mtls_raw, exdir = dir_tmp, tar = "internal")
    ),
    error = function(e) 1L
  )
  if (!identical(as.integer(estado), 0L)) {
    avisar(
      "Se omiti\u00f3 el archivo da\u00f1ado o incompleto ", nombre,
      ". Revisa que la descarga est\u00e9 completa."
    )
    return(list())
  }

  formato <- if (es_gz) "tar.gz" else "tar"
  candidatos <- list()

  for (i in seq_along(mtls_limpios)) {
    ruta_ext <- file.path(dir_tmp, mtls_limpios[i])
    if (!file.exists(ruta_ext)) {
      avisar(
        "Se omiti\u00f3 el archivo da\u00f1ado o incompleto ", nombre,
        ". No se pudo extraer su archivo MTL."
      )
      next
    }
    lineas <- tryCatch(
      readLines(ruta_ext, warn = FALSE, encoding = "UTF-8"),
      error = function(e) NULL
    )
    if (is.null(lineas) || !length(lineas)) {
      avisar(
        "Se omiti\u00f3 el archivo da\u00f1ado o incompleto ", nombre,
        ". No se pudo leer su archivo MTL."
      )
      next
    }
    cand <- inspeccionar_mtl_landsat(
      lineas_mtl     = lineas,
      formato        = formato,
      ruta_entrada   = ruta_tar,
      nombre_visible = nombre
    )
    if (!is.null(cand)) {
      candidatos[[length(candidatos) + 1L]] <- cand
    }
  }

  candidatos
}
