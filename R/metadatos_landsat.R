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

#' Leer una cadena ASCII terminada en byte nulo desde un bloque TAR
#'
#' @param raw_bytes Vector `raw`.
#' @return Cadena de texto de longitud 1.
#' @noRd
leer_cadena_tar <- function(raw_bytes) {
  nulo <- which(raw_bytes == as.raw(0L))
  if (length(nulo) > 0L) {
    raw_bytes <- raw_bytes[seq_len(nulo[1L] - 1L)]
  }
  if (!length(raw_bytes)) {
    return("")
  }
  rawToChar(raw_bytes)
}

#' Convertir un campo numérico de encabezado TAR (octal o binario base 256)
#'
#' @param raw_bytes Vector `raw` con los bytes del campo.
#' @return Valor numérico (`double`) o `NA_real_` si no es válido.
#' @noRd
parsear_octal_tar <- function(raw_bytes) {
  if (!length(raw_bytes)) {
    return(NA_real_)
  }
  primero <- as.integer(raw_bytes[1L])
  if (primero >= 128L) {
    val <- as.numeric(primero - 128L)
    for (b in as.integer(raw_bytes[-1L])) {
      val <- val * 256 + b
    }
    return(val)
  }
  txt <- trimws(leer_cadena_tar(raw_bytes))
  if (!nzchar(txt)) {
    return(0)
  }
  if (!grepl("^[0-7]+$", txt)) {
    return(NA_real_)
  }
  digitos <- as.numeric(strsplit(txt, "", fixed = TRUE)[[1L]])
  val <- 0
  for (d in digitos) {
    val <- val * 8 + d
  }
  val
}

#' Validar la suma de comprobación de un encabezado TAR de 512 bytes
#'
#' @param hdr Vector `raw` de longitud 512.
#' @return `TRUE` si la suma coincide; `FALSE` en caso contrario.
#' @noRd
validar_checksum_tar <- function(hdr) {
  txt <- trimws(leer_cadena_tar(hdr[149:156]))
  if (!nzchar(txt) || !grepl("^[0-7]+$", txt)) {
    return(FALSE)
  }
  esperado <- parsear_octal_tar(hdr[149:156])
  if (!is.finite(esperado)) {
    return(FALSE)
  }
  hdr_chk <- hdr
  hdr_chk[149:156] <- as.raw(32L)
  bytes_int <- as.integer(hdr_chk)
  if (identical(as.numeric(sum(bytes_int)), esperado)) {
    return(TRUE)
  }
  suma_signo <- sum(ifelse(bytes_int >= 128L, bytes_int - 256L, bytes_int))
  identical(as.numeric(suma_signo), esperado)
}

#' Interpretar registros `path` y `size` de un encabezado extendido PAX
#'
#' @param raw_bytes Vector `raw` con el contenido del encabezado PAX.
#' @return Lista nombrada con los campos `path` y/o `size` encontrados.
#' @noRd
parsear_pax_tar <- function(raw_bytes) {
  out <- list()
  n <- length(raw_bytes)
  pos <- 1L
  while (pos <= n) {
    esp <- which(raw_bytes[pos:n] == as.raw(32L))
    if (!length(esp)) {
      break
    }
    idx_esp <- pos + esp[1L] - 1L
    if (idx_esp <= pos) {
      break
    }
    rec_len <- suppressWarnings(
      as.integer(rawToChar(raw_bytes[pos:(idx_esp - 1L)]))
    )
    if (is.na(rec_len) || rec_len <= (idx_esp - pos + 1L) || (pos + rec_len - 1L) > n) {
      break
    }
    fin <- pos + rec_len - 1L
    fin_dato <- if (raw_bytes[fin] == as.raw(10L)) fin - 1L else fin
    if (fin_dato > idx_esp) {
      dato <- raw_bytes[(idx_esp + 1L):fin_dato]
      eq <- which(dato == as.raw(61L))
      if (length(eq) > 0L && eq[1L] > 1L) {
        clave <- rawToChar(dato[seq_len(eq[1L] - 1L)])
        valor <- if (eq[1L] < length(dato)) {
          rawToChar(dato[(eq[1L] + 1L):length(dato)])
        } else {
          ""
        }
        if (clave %in% c("path", "size")) {
          out[[clave]] <- valor
        }
      }
    }
    pos <- pos + rec_len
  }
  out
}

#' Leer exactamente `n_bytes` desde una conexión binaria sin usar `seek()`
#'
#' @param con Conexión abierta en modo `"rb"`.
#' @param n_bytes Cantidad total de bytes a leer.
#' @param tam_trozo Tamaño máximo por lectura (`16777216L`, 16 MB).
#' @return Vector `raw` de longitud `n_bytes`, o `NULL` si se corta antes.
#' @noRd
leer_bytes_exactos_tar <- function(con, n_bytes, tam_trozo = 16777216L) {
  if (n_bytes == 0) {
    return(raw(0))
  }
  if (n_bytes <= tam_trozo) {
    pedir <- as.integer(n_bytes)
    datos <- readBin(con, what = "raw", n = pedir)
    if (length(datos) < pedir) {
      return(NULL)
    }
    return(datos)
  }
  partes <- list()
  restante <- n_bytes
  while (restante > 0) {
    pedir <- as.integer(min(restante, tam_trozo))
    trozo <- readBin(con, what = "raw", n = pedir)
    if (length(trozo) < pedir) {
      return(NULL)
    }
    partes[[length(partes) + 1L]] <- trozo
    restante <- restante - pedir
  }
  unlist(partes, use.names = FALSE)
}

#' Saltar `n_bytes` de una conexión binaria leyendo en trozos sin `seek()`
#'
#' @param con Conexión abierta en modo `"rb"`.
#' @param n_bytes Cantidad de bytes a descartar.
#' @param tam_trozo Tamaño de cada lectura (`16777216L`, 16 MB).
#' @return `TRUE` si se leyeron todos los bytes; `FALSE` si el archivo terminó antes.
#' @noRd
saltar_bytes_tar <- function(con, n_bytes, tam_trozo = 16777216L) {
  restante <- n_bytes
  while (restante > 0) {
    pedir <- as.integer(min(restante, tam_trozo))
    trozo <- readBin(con, what = "raw", n = pedir)
    if (length(trozo) < pedir) {
      return(FALSE)
    }
    restante <- restante - pedir
  }
  TRUE
}

#' Convertir el contenido binario de un archivo de texto a líneas UTF-8
#'
#' @param datos Vector `raw`.
#' @return Vector de caracteres con las líneas del archivo.
#' @noRd
raw_a_lineas <- function(datos) {
  if (!length(datos)) {
    return(character(0))
  }
  rc <- rawConnection(datos, open = "rb")
  on.exit(try(close(rc), silent = TRUE), add = TRUE)
  readLines(rc, warn = FALSE, encoding = "UTF-8")
}

#' Recorrer un `.tar`, `.tar.gz` o `.tgz` una sola vez y leer los `*_MTL.txt` en memoria
#'
#' Recorre secuencialmente los encabezados de 512 bytes validando la suma de
#' comprobación, salta el contenido de los demás archivos en trozos de 16 MB
#' sin usar `seek()` y sigue hasta el cierre del archivo para detectar
#' archivos dañados o truncados.
#'
#' @param ruta_tar Ruta completa al archivo `.tar`, `.tar.gz` o `.tgz`.
#' @param es_gz Lógico; `TRUE` para `.tar.gz` o `.tgz`.
#' @param incluir_archivos Lógico; si es `TRUE`, devuelve una lista con `mtls`
#'   (cada uno con `ruta_interna` y `lineas`) y `archivos` (vector de rutas
#'   internas normales sin prefijo `./`) obtenida en esa misma pasada.
#' @return Lista de vectores de líneas (cuando `incluir_archivos = FALSE`),
#'   lista con `mtls` y `archivos` (cuando `incluir_archivos = TRUE`), o `NULL`
#'   si el archivo está dañado o incompleto.
#' @noRd
leer_mtls_desde_tar <- function(ruta_tar, es_gz, incluir_archivos = FALSE) {
  tam_trozo <- 16777216L

  tryCatch({
    con <- if (es_gz) {
      gzfile(ruta_tar, open = "rb")
    } else {
      file(ruta_tar, open = "rb")
    }
    on.exit(try(close(con), silent = TRUE), add = TRUE)

    mtls <- list()
    mtls_info <- list()
    archivos_internos <- character(0)
    pax_prox <- list()
    pax_global <- list()
    gnu_nombre_prox <- NULL
    bloques_cero <- 0L

    repeat {
      hdr <- readBin(con, what = "raw", n = 512L)
      n_hdr <- length(hdr)
      if (n_hdr == 0L) {
        if (bloques_cero < 2L) {
          return(NULL)
        }
        break
      }
      if (n_hdr < 512L) {
        return(NULL)
      }

      if (all(hdr == as.raw(0L))) {
        bloques_cero <- bloques_cero + 1L
        if (bloques_cero >= 2L) {
          repeat {
            resto <- readBin(con, what = "raw", n = tam_trozo)
            if (!length(resto)) {
              break
            }
          }
          break
        }
        next
      }

      bloques_cero <- 0L
      if (!validar_checksum_tar(hdr)) {
        return(NULL)
      }

      nombre <- leer_cadena_tar(hdr[1:100])
      magic <- leer_cadena_tar(hdr[258:263])
      if (startsWith(magic, "ustar")) {
        prefijo <- leer_cadena_tar(hdr[346:500])
        if (nzchar(prefijo)) {
          nombre <- paste0(prefijo, "/", nombre)
        }
      }

      tamano <- parsear_octal_tar(hdr[125:136])
      if (is.na(tamano) || tamano < 0) {
        return(NULL)
      }

      tipo_raw <- hdr[157L]
      tipo <- if (tipo_raw == as.raw(0L)) "" else rawToChar(tipo_raw)

      if (!(tipo %in% c("x", "g", "L"))) {
        if (!is.null(gnu_nombre_prox)) {
          nombre <- gnu_nombre_prox
        } else if (!is.null(pax_prox$path)) {
          nombre <- pax_prox$path
        } else if (!is.null(pax_global$path)) {
          nombre <- pax_global$path
        }

        size_pax <- if (!is.null(pax_prox$size)) pax_prox$size else pax_global$size
        if (!is.null(size_pax)) {
          tam_pax <- suppressWarnings(as.numeric(size_pax))
          if (is.finite(tam_pax) && tam_pax >= 0) {
            tamano <- tam_pax
          }
        }
        pax_prox <- list()
        gnu_nombre_prox <- NULL
      }

      tam_bloques <- if (tamano > 0) ceiling(tamano / 512) * 512 else 0
      relleno <- tam_bloques - tamano
      es_normal <- tipo %in% c("0", "")
      nombre_limpio <- sub("^[.]/+", "", nombre)
      if (isTRUE(incluir_archivos) && es_normal && nzchar(nombre_limpio)) {
        archivos_internos <- c(archivos_internos, nombre_limpio)
      }

      if (tipo %in% c("x", "g") && tamano > 0 && tamano <= 1048576) {
        datos <- leer_bytes_exactos_tar(con, tamano, tam_trozo)
        if (is.null(datos) || !saltar_bytes_tar(con, relleno, tam_trozo)) {
          return(NULL)
        }
        meta_pax <- parsear_pax_tar(datos)
        if (tipo == "x") {
          pax_prox <- meta_pax
        } else {
          for (k in names(meta_pax)) {
            pax_global[[k]] <- meta_pax[[k]]
          }
        }
      } else if (tipo == "L" && tamano > 0 && tamano <= 1048576) {
        datos <- leer_bytes_exactos_tar(con, tamano, tam_trozo)
        if (is.null(datos) || !saltar_bytes_tar(con, relleno, tam_trozo)) {
          return(NULL)
        }
        gnu_nombre_prox <- leer_cadena_tar(datos)
      } else if (es_normal && grepl("_MTL[.]txt$", nombre_limpio, ignore.case = TRUE)) {
        datos <- leer_bytes_exactos_tar(con, tamano, tam_trozo)
        if (is.null(datos) || !saltar_bytes_tar(con, relleno, tam_trozo)) {
          return(NULL)
        }
        lineas_mtl <- raw_a_lineas(datos)
        mtls[[length(mtls) + 1L]] <- lineas_mtl
        if (isTRUE(incluir_archivos)) {
          mtls_info[[length(mtls_info) + 1L]] <- list(
            ruta_interna = nombre_limpio,
            lineas       = lineas_mtl
          )
        }
      } else {
        if (tam_bloques > 0 && !saltar_bytes_tar(con, tam_bloques, tam_trozo)) {
          return(NULL)
        }
      }
    }

    if (isTRUE(incluir_archivos)) {
      list(mtls = mtls_info, archivos = archivos_internos)
    } else {
      mtls
    }
  }, error = function(e) NULL)
}

#' Obtener el mapa de números de banda Landsat por nombre espectral y grupo
#'
#' @param grupo `"OLI"`, `"TM"` o `"ETM"`.
#' @return Vector entero nombrado (`azul`, `verde`, `rojo`, `nir`, `swir1`, `swir2`).
#' @noRd
mapa_bandas_landsat <- function(grupo) {
  if (identical(grupo, "OLI")) {
    c(azul = 2L, verde = 3L, rojo = 4L, nir = 5L, swir1 = 6L, swir2 = 7L)
  } else if (grupo %in% c("TM", "ETM")) {
    c(azul = 1L, verde = 2L, rojo = 3L, nir = 4L, swir1 = 5L, swir2 = 7L)
  } else {
    detener(
      paste0("El grupo de sensor Landsat \"", grupo, "\" no es compatible."),
      "Usa escenas Landsat 4, 5, 7, 8 o 9 Collection 2 Level-2."
    )
  }
}

#' Obtener las longitudes de onda centrales (nm) de Landsat para el cálculo de FAI
#'
#' @param grupo `"OLI"`, `"TM"` o `"ETM"`.
#' @return Vector numérico nombrado (`rojo`, `nir`, `swir1`).
#' @noRd
longitudes_landsat <- function(grupo) {
  switch(
    grupo,
    TM  = c(rojo = 660, nir = 830, swir1 = 1650),
    ETM = c(rojo = 660, nir = 835, swir1 = 1650),
    OLI = c(rojo = 655, nir = 865, swir1 = 1609),
    detener(
      paste0("El grupo de sensor Landsat \"", grupo, "\" no es compatible."),
      "Usa escenas Landsat 4, 5, 7, 8 o 9 Collection 2 Level-2."
    )
  )
}

#' Inspeccionar un archivo `.tar`, `.tar.gz` o `.tgz` buscando escenas Landsat
#'
#' Recorre el archivo una sola vez en memoria sin extraer archivos temporales.
#'
#' @param ruta_tar Ruta completa al archivo `.tar`, `.tar.gz` o `.tgz`.
#' @param indice Número actual dentro del lote de archivos comprimidos, o `NULL`.
#' @param total Total de archivos comprimidos a revisar, o `NULL`.
#' @return Lista de candidatos válidos (puede estar vacía).
#' @noRd
inspeccionar_tar_landsat <- function(ruta_tar, indice = NULL, total = NULL) {
  es_gz <- es_tar_gz(ruta_tar)
  nombre <- basename(ruta_tar)

  informar_avance_comprimido(
    nombre = nombre,
    indice = indice,
    total  = total,
    es_gz  = es_gz
  )

  mtls <- leer_mtls_desde_tar(ruta_tar, es_gz = es_gz)
  if (is.null(mtls)) {
    avisar(
      "Se omiti\u00f3 el archivo da\u00f1ado o incompleto ", nombre,
      ". Revisa que la descarga est\u00e9 completa."
    )
    return(list())
  }

  if (!length(mtls)) {
    return(list())
  }

  formato <- if (es_gz) "tar.gz" else "tar"
  candidatos <- list()

  for (lineas in mtls) {
    if (!length(lineas)) {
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
