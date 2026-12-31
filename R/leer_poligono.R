#' Leer y validar un polígono de zona de estudio
#'
#' Lee un archivo vectorial de polígonos (`.shp`, `.kml`, `.kmz` o `.gpkg`), verifica
#' que tenga sistema de coordenadas y geometría de polígonos, repara los cruces si
#' existen y devuelve el resultado listo para recortar imágenes satelitales.
#'
#' La función conserva el sistema de coordenadas original del archivo. La
#' reproyección al sistema de coordenadas de cada escena se realiza en
#' [leer_escenas()]. El archivo de entrada no se modifica ni se escriben archivos
#' junto a él.
#'
#' En archivos `.kml` y `.kmz` se utiliza un lector propio con sistema de coordenadas
#' `EPSG:4326`, que conserva huecos y polígonos múltiples; la única columna disponible
#' para `campo_id` es `"name"`. En archivos GeoPackage (`.gpkg`) con varias capas se
#' utiliza la primera que contenga polígonos y se emite una advertencia que indica
#' cuál se eligió.
#'
#' @param archivo Ruta a un solo archivo de polígonos en formato `.shp`, `.kml`,
#'   `.kmz` o `.gpkg`, sin distinguir mayúsculas ni minúsculas en la extensión.
#' @param campo_id Nombre de la columna que separa varias zonas de estudio. Por
#'   defecto es `NULL`, que une todos los polígonos en una sola zona llamada
#'   `"zona_total"`. Si se indica una columna, los valores repetidos se unen en una
#'   sola zona y los valores vacíos o `NA` reciben el nombre `"unidad_1"`,
#'   `"unidad_2"`, según su posición en el archivo.
#'
#' @return Un objeto `SpatVector` de polígonos de `terra`, en el sistema de
#'   coordenadas del archivo de entrada, con una sola columna llamada `id_unidad`.
#'
#' @seealso [leer_escenas()] para abrir las imágenes recortadas a la zona.
#'
#' @export
#'
#' @examples
#' # Polígonos de ejemplo que vienen con el paquete: un lago y un bosque
#' archivo <- system.file("ejemplos", "zonas.gpkg", package = "Respectrales")
#'
#' # Todo junto, como una sola zona
#' zona <- leer_poligono(archivo)
#' zona$id_unidad
#'
#' # Cada zona por separado, con el nombre que tiene en la columna "nombre"
#' zonas <- leer_poligono(archivo, campo_id = "nombre")
#' zonas$id_unidad
#' terra::plot(zonas, "id_unidad", axes = FALSE)
#'
#' \dontrun{
#' # Con archivos propios
#' leer_poligono("C:/proyecto/area_estudio.kml")
#' leer_poligono("C:/proyecto/parques.shp", campo_id = "nombre")
#' }
leer_poligono <- function(archivo, campo_id = NULL) {
  if (missing(archivo)) {
    detener_argumento_obligatorio(
      funcion   = "leer_poligono",
      que_falta = "Falta indicar 'archivo' (la ruta al pol\u00edgono .shp, .kml, .kmz o .gpkg).",
      ejemplo   = "leer_poligono(\"C:/proyecto/area_estudio.gpkg\")"
    )
  }

  args <- validar_argumentos_poligono(archivo = archivo, campo_id = campo_id)
  ruta <- args$ruta
  tipo <- args$tipo
  campo_id <- args$campo_id

  if (identical(tipo, "shp")) {
    validar_companeros_shp(ruta)
  }

  if (tipo %in% c("kml", "kmz")) {
    leido <- leer_poligono_kml(ruta = ruta, tipo = tipo)
  } else if (identical(tipo, "gpkg")) {
    leido <- leer_poligono_gpkg(ruta = ruta)
  } else {
    leido <- leer_poligono_shp(ruta = ruta)
  }

  v <- leido$vect
  hallado <- leido$hallado

  if (is.null(v) || nrow(v) == 0L || !identical(terra::geomtype(v), "polygons")) {
    detalle <- switch(
      hallado,
      lines  = " (contiene l\u00edneas o rutas)",
      points = " (contiene puntos o marcadores)",
      ""
    )
    detener(
      paste0("El archivo no contiene pol\u00edgonos", detalle),
      paste0(
        "Dibuja o exporta una capa de pol\u00edgonos ",
        "(en Google Earth: Agregar > Pol\u00edgono; en QGIS: capa de tipo Pol\u00edgono)."
      )
    )
  }

  crs_origen <- terra::crs(v)
  if (crs_indefinido(crs_origen)) {
    detener(
      "El pol\u00edgono no tiene sistema de coordenadas",
      "Asigna un sistema de coordenadas en QGIS y gu\u00e1rdalo de nuevo."
    )
  }

  if (length(names(v)) > 0L) {
    names(v) <- asegurar_utf8(names(v))
  }

  if (!is.null(campo_id)) {
    columnas <- names(v)
    if (!campo_id %in% columnas) {
      disponibles <- if (length(columnas) > 0L) {
        paste(columnas, collapse = ", ")
      } else {
        "sin columnas de atributos"
      }
      detener(
        paste0(
          "La columna '", campo_id, "' no existe en el pol\u00edgono ",
          "(columnas disponibles: ", disponibles, ")"
        ),
        "Usa una de las columnas disponibles o deja campo_id = NULL para unir todos los pol\u00edgonos."
      )
    }

    valores_orig <- as.data.frame(v)[[campo_id]]
    es_na_orig <- is.na(valores_orig)
    valores <- asegurar_utf8(as.character(valores_orig))
    ids_u <- trimws(valores)
    vacios <- es_na_orig | is.na(ids_u) | !nzchar(ids_u)
    if (any(vacios)) {
      ids_u[vacios] <- paste0("unidad_", which(vacios))
    }
    v$id_unidad <- ids_u
  }

  v <- reparar_poligonos_invalidos(v)

  if (is.null(campo_id)) {
    v <- terra::aggregate(v)
    v$id_unidad <- "zona_total"
    v <- v[, "id_unidad"]
  } else {
    v <- v[, "id_unidad"]
    if (anyDuplicated(v$id_unidad) > 0L) {
      v <- terra::aggregate(v, by = "id_unidad")
      v <- v[, "id_unidad"]
    }
  }

  area_ha <- sum(terra::expanse(v, unit = "ha"), na.rm = TRUE)
  n_zonas <- nrow(v)
  etiqueta_zonas <- if (n_zonas == 1L) "1 zona" else paste0(n_zonas, " zonas")
  informar(
    "Pol\u00edgono le\u00eddo: ", basename(ruta),
    " (", etiqueta_zonas, ", ", sprintf("%.1f", area_ha), " ha)."
  )

  v
}

#' Validar los argumentos de entrada de leer_poligono()
#'
#' @param archivo Ruta proporcionada por el usuario.
#' @param campo_id Nombre de columna o `NULL`.
#'
#' @return Lista con `ruta` normalizada, `tipo` en minúsculas y `campo_id`.
#' @noRd
validar_argumentos_poligono <- function(archivo, campo_id) {
  if (missing(archivo) || !is.character(archivo) || length(archivo) != 1L ||
      is.na(archivo) || !nzchar(trimws(archivo))) {
    detener(
      "Debes indicar la ruta de un solo archivo de pol\u00edgono",
      "Escribe la ruta entre comillas a un archivo .shp, .kml, .kmz o .gpkg."
    )
  }

  ruta <- normalizePath(archivo, winslash = "/", mustWork = FALSE)

  if (dir.exists(ruta)) {
    detener(
      paste0("La ruta indicada es una carpeta, no un archivo: ", ruta),
      "Indica el archivo completo del pol\u00edgono (.shp, .kml, .kmz o .gpkg)."
    )
  }

  if (!file.exists(ruta)) {
    detener(
      paste0("No encontr\u00e9 el archivo de pol\u00edgono: ", ruta),
      "Revisa la ruta y el nombre del archivo (usa barras /)."
    )
  }

  nombre <- basename(ruta)
  tipo <- if (grepl("[.][^./\\\\]+$", nombre)) {
    tolower(sub("^.*[.]", "", nombre))
  } else {
    ""
  }

  if (!tipo %in% c("shp", "kml", "kmz", "gpkg")) {
    detener(
      paste0("El formato del archivo no se admite: ", nombre),
      "Usa un pol\u00edgono en formato .shp, .kml, .kmz o .gpkg."
    )
  }

  if (!is.null(campo_id)) {
    if (!is.character(campo_id) || length(campo_id) != 1L ||
        is.na(campo_id) || !nzchar(trimws(campo_id))) {
      detener(
        "El argumento campo_id debe ser NULL o el nombre de una sola columna",
        "Indica un nombre de columna entre comillas o deja campo_id = NULL."
      )
    }
    campo_id <- trimws(campo_id)
  }

  list(ruta = ruta, tipo = tipo, campo_id = campo_id)
}

#' Verificar que existan .shx, .dbf y .prj junto al .shp
#'
#' @param ruta Ruta normalizada al archivo `.shp`.
#'
#' @return `TRUE` de forma invisible si están todos los archivos requeridos.
#' @noRd
validar_companeros_shp <- function(ruta) {
  carpeta <- dirname(ruta)
  base_shp <- sub("[.][^.]*$", "", basename(ruta))
  archivos_dir <- list.files(carpeta, all.files = TRUE)
  archivos_lower <- tolower(archivos_dir)

  for (ext in c("shx", "dbf", "prj")) {
    candidatos <- file.path(carpeta, paste0(base_shp, ".", c(ext, toupper(ext))))
    esperado_lower <- tolower(paste0(base_shp, ".", ext))
    existe <- any(file.exists(candidatos)) || any(archivos_lower == esperado_lower)

    if (!existe) {
      extra <- if (identical(ext, "prj")) " (no tiene sistema de coordenadas)" else ""
      detener(
        paste0("Al shapefile le falta el archivo .", ext, extra),
        paste0(
          "Copia juntos los archivos .shp, .shx, .dbf y .prj en la misma carpeta, ",
          "o exporta el pol\u00edgono como GeoPackage (.gpkg) desde QGIS."
        )
      )
    }
  }

  invisible(TRUE)
}

#' Extraer matriz de coordenadas y nombres desde texto KML
#'
#' @param texto Contenido XML del KML en una sola cadena de texto.
#' @param devolver_nombres Si es `TRUE`, devuelve lista con `matriz` y
#'   `nombres`; si es `FALSE`, solo la matriz de cinco columnas.
#'
#' @return Matriz numérica (`obj_id`, `part_k`, `x`, `y`, `hole`) o lista con
#'   `matriz` y `nombres`.
#' @noRd
kml_a_matriz <- function(texto, devolver_nombres = FALSE) {
  bloques <- function(x, etiqueta) {
    patron <- paste0("(?s)<(\\w+:)?", etiqueta, "\\b[^>]*>.*?</(\\w+:)?", etiqueta, ">")
    regmatches(x, gregexpr(patron, x, perl = TRUE))[[1L]]
  }

  desescapar_xml <- function(x) {
    x <- gsub("&lt;", "<", x, fixed = TRUE)
    x <- gsub("&gt;", ">", x, fixed = TRUE)
    x <- gsub("&quot;", "\"", x, fixed = TRUE)
    x <- gsub("&apos;", "'", x, fixed = TRUE)
    gsub("&amp;", "&", x, fixed = TRUE)
  }

  extraer_nombre <- function(pm) {
    patron <- "(?s)<(\\w+:)?name\\b[^>]*>(.*?)</(\\w+:)?name>"
    m <- regexpr(patron, pm, perl = TRUE)
    if (m[1L] < 0L) {
      return(NA_character_)
    }
    bloque <- regmatches(pm, m)
    nm <- sub("(?s)^<(\\w+:)?name\\b[^>]*>", "", bloque, perl = TRUE)
    nm <- sub("(?s)</(\\w+:)?name>$", "", nm, perl = TRUE)
    nm <- trimws(nm)
    if (grepl("^<!\\[CDATA\\[.*\\]\\]>$", nm)) {
      nm <- sub("^<!\\[CDATA\\[", "", nm)
      nm <- sub("\\]\\]>$", "", nm)
      nm <- trimws(nm)
    } else {
      nm <- trimws(desescapar_xml(nm))
    }
    if (!nzchar(nm)) NA_character_ else nm
  }

  coordenadas <- function(x) {
    if (is.na(x) || !nzchar(x)) {
      return(matrix(numeric(0), ncol = 2L))
    }
    t_coord <- sub(
      "(?s).*<(\\w+:)?coordinates\\b[^>]*>(.*?)</(\\w+:)?coordinates>.*",
      "\\2",
      x,
      perl = TRUE
    )
    if (identical(t_coord, x)) {
      return(matrix(numeric(0), ncol = 2L))
    }
    tok <- strsplit(trimws(gsub("\\s*,\\s*", ",", t_coord)), "\\s+")[[1L]]
    tok <- tok[nzchar(tok)]
    if (length(tok) == 0L) {
      return(matrix(numeric(0), ncol = 2L))
    }
    partes <- strsplit(tok, ",", fixed = TRUE)
    xs <- vapply(
      partes,
      function(p) if (length(p) >= 2L) p[1L] else NA_character_,
      character(1L)
    )
    ys <- vapply(
      partes,
      function(p) if (length(p) >= 2L) p[2L] else NA_character_,
      character(1L)
    )
    xy <- suppressWarnings(cbind(as.numeric(xs), as.numeric(ys)))
    xy[stats::complete.cases(xy), , drop = FALSE]
  }

  extraer_anillos <- function(pg) {
    ext_anillo <- bloques(pg, "outerBoundaryIs")
    if (length(ext_anillo) == 0L) {
      return(list())
    }
    xy_ext <- coordenadas(ext_anillo[1L])
    if (nrow(xy_ext) < 3L) {
      return(list())
    }
    anillos_ok <- list(list(xy = xy_ext, hole = 0L))
    huecos <- unlist(lapply(bloques(pg, "innerBoundaryIs"), bloques, "LinearRing"))
    for (h in huecos) {
      xy_int <- coordenadas(h)
      if (nrow(xy_int) >= 3L) {
        anillos_ok[[length(anillos_ok) + 1L]] <- list(xy = xy_int, hole = 1L)
      }
    }
    anillos_ok
  }

  filas <- list()
  nombres_pm <- character(0)
  placemarks <- bloques(texto, "Placemark")

  if (length(placemarks) > 0L) {
    obj_id <- 0L
    for (pm in placemarks) {
      pols <- bloques(pm, "Polygon")
      if (length(pols) == 0L) {
        next
      }
      nm <- extraer_nombre(pm)
      part_k <- 0L
      for (pg in pols) {
        anillos_ok <- extraer_anillos(pg)
        if (length(anillos_ok) > 0L) {
          if (part_k == 0L) {
            obj_id <- obj_id + 1L
            nombres_pm[obj_id] <- nm
          }
          part_k <- part_k + 1L
          for (a in anillos_ok) {
            filas[[length(filas) + 1L]] <- cbind(obj_id, part_k, a$xy, a$hole)
          }
        }
      }
    }
  } else {
    poligonos <- bloques(texto, "Polygon")
    obj_id <- 0L
    for (pg in poligonos) {
      anillos_ok <- extraer_anillos(pg)
      if (length(anillos_ok) > 0L) {
        obj_id <- obj_id + 1L
        nombres_pm[obj_id] <- NA_character_
        for (a in anillos_ok) {
          filas[[length(filas) + 1L]] <- cbind(obj_id, 1L, a$xy, a$hole)
        }
      }
    }
  }

  mat <- if (length(filas) > 0L) do.call(rbind, filas) else NULL
  if (isTRUE(devolver_nombres)) {
    list(matriz = mat, nombres = nombres_pm)
  } else {
    mat
  }
}

#' Leer texto XML de un archivo KML o KMZ
#'
#' @param ruta Ruta normalizada al archivo `.kml` o `.kmz`.
#' @param tipo `"kml"` o `"kmz"`.
#'
#' @return Cadena de texto con el contenido KML concatenado.
#' @noRd
leer_texto_kml <- function(ruta, tipo) {
  if (identical(tipo, "kmz")) {
    dir_tmp <- tempfile("respectrales_kmz_")
    dir.create(dir_tmp, recursive = TRUE, showWarnings = FALSE)
    on.exit(unlink(dir_tmp, recursive = TRUE, force = TRUE), add = TRUE)

    extraidos <- tryCatch(
      utils::unzip(ruta, exdir = dir_tmp),
      warning = function(w) {
        detener(
          paste0("El archivo KMZ est\u00e1 da\u00f1ado y no se puede leer: ", basename(ruta)),
          "Vuelve a exportarlo desde Google Earth o QGIS."
        )
      },
      error = function(e) {
        detener(
          paste0("El archivo KMZ est\u00e1 da\u00f1ado y no se puede leer: ", basename(ruta)),
          "Vuelve a exportarlo desde Google Earth o QGIS."
        )
      }
    )

    archivos_kml <- extraidos[grepl("[.]kml$", extraidos, ignore.case = TRUE)]
    if (length(archivos_kml) == 0L) {
      detener(
        paste0("El archivo KMZ est\u00e1 da\u00f1ado o no contiene ning\u00fan archivo KML: ", basename(ruta)),
        "Vuelve a exportarlo desde Google Earth o QGIS."
      )
    }
  } else {
    archivos_kml <- ruta
  }

  lineas <- tryCatch(
    unlist(lapply(archivos_kml, function(f) {
      asegurar_utf8(readLines(f, warn = FALSE, encoding = "UTF-8"))
    })),
    error = function(e) {
      detener(
        paste0("El archivo est\u00e1 da\u00f1ado y no se puede leer: ", basename(ruta)),
        "Vuelve a guardarlo o exportarlo desde Google Earth o QGIS."
      )
    }
  )

  quitar_comentarios_xml(paste(lineas, collapse = "\n"))
}

#' Quitar los comentarios de un texto XML
#'
#' Un polígono dentro de un comentario está desactivado y no forma parte de la zona. Un
#' comentario sin cerrar se deja como está.
#'
#' @noRd
quitar_comentarios_xml <- function(texto) {
  partes <- strsplit(texto, "<!--", fixed = TRUE)[[1L]]
  if (length(partes) < 2L) {
    return(texto)
  }
  cierre <- regexpr("-->", partes, fixed = TRUE)
  resto <- ifelse(cierre > 0L, substring(partes, cierre + 3L), paste0("<!--", partes))
  paste(c(partes[1L], resto[-1L]), collapse = "")
}

#' Leer un polígono desde KML o KMZ usando el lector propio
#'
#' @param ruta Ruta normalizada al archivo `.kml` o `.kmz`.
#' @param tipo `"kml"` o `"kmz"`.
#'
#' @return Lista con `vect` (`SpatVector` o `NULL`) y `hallado` (`""`,
#'   `"lines"` o `"points"`).
#' @noRd
leer_poligono_kml <- function(ruta, tipo) {
  texto <- leer_texto_kml(ruta = ruta, tipo = tipo)

  tiene_xml <- grepl(
    "<(\\w+:)?(kml|Document|Folder|Placemark|Polygon|LineString|Point)\\b",
    texto,
    perl = TRUE
  )
  if (!tiene_xml) {
    detener(
      paste0("El archivo ", toupper(tipo), " est\u00e1 da\u00f1ado y no se puede leer: ", basename(ruta)),
      "Vuelve a exportarlo desde Google Earth o QGIS."
    )
  }

  res_kml <- withCallingHandlers(
    kml_a_matriz(texto, devolver_nombres = TRUE),
    warning = function(w) {
      if (grepl("match limit|recursion limit|PCRE", conditionMessage(w), ignore.case = TRUE)) {
        detener(
          paste0("El archivo ", toupper(tipo), " es demasiado grande para leerlo: ", basename(ruta)),
          "\u00c1brelo en QGIS y gu\u00e1rdalo como GeoPackage (.gpkg)."
        )
      }
    }
  )
  m <- res_kml$matriz

  hallado <- if (grepl("<(\\w+:)?LineString\\b", texto, perl = TRUE)) {
    "lines"
  } else if (grepl("<(\\w+:)?Point\\b", texto, perl = TRUE)) {
    "points"
  } else {
    ""
  }

  if (is.null(m) || nrow(m) == 0L) {
    return(list(vect = NULL, hallado = hallado))
  }

  atrib_df <- data.frame(name = res_kml$nombres, stringsAsFactors = FALSE)
  v <- tryCatch(
    terra::vect(m[, 1:5, drop = FALSE], type = "polygons", atts = atrib_df, crs = "EPSG:4326"),
    error = function(e) {
      detener(
        paste0("El archivo ", toupper(tipo), " est\u00e1 da\u00f1ado y no se puede leer: ", basename(ruta)),
        "Vuelve a exportarlo desde Google Earth o QGIS."
      )
    }
  )

  list(vect = v, hallado = "polygons")
}

#' Leer un polígono desde un archivo GeoPackage
#'
#' @param ruta Ruta normalizada al archivo `.gpkg`.
#'
#' @return Lista con `vect` (`SpatVector` o `NULL`) y `hallado`.
#' @noRd
leer_poligono_gpkg <- function(ruta) {
  capas <- tryCatch(
    terra::vector_layers(ruta),
    error = function(e) {
      detener(
        paste0("El archivo GeoPackage est\u00e1 da\u00f1ado y no se puede leer: ", basename(ruta)),
        "Vuelve a exportarlo desde QGIS."
      )
    }
  )

  if (length(capas) == 0L) {
    detener(
      paste0("El archivo GeoPackage est\u00e1 da\u00f1ado o no tiene capas: ", basename(ruta)),
      "Vuelve a exportarlo desde QGIS."
    )
  }

  if (length(capas) == 1L) {
    v_raw <- tryCatch(
      terra::vect(ruta, layer = capas[1L]),
      error = function(e) {
        detener(
          paste0("El archivo GeoPackage est\u00e1 da\u00f1ado y no se puede leer: ", basename(ruta)),
          "Vuelve a exportarlo desde QGIS."
        )
      }
    )
    return(list(vect = v_raw, hallado = terra::geomtype(v_raw)))
  }

  hallado_alterno <- ""
  for (capa in capas) {
    v_cand <- tryCatch(
      terra::vect(ruta, layer = capa),
      error = function(e) NULL
    )
    if (is.null(v_cand)) {
      next
    }
    tipo_geom <- terra::geomtype(v_cand)
    if (identical(tipo_geom, "polygons") && nrow(v_cand) > 0L) {
      avisar(
        "El archivo GeoPackage tiene ", length(capas),
        " capas; se us\u00f3 la primera capa de pol\u00edgonos: '", capa, "'."
      )
      return(list(vect = v_cand, hallado = "polygons"))
    }
    if (!nzchar(hallado_alterno) && tipo_geom %in% c("lines", "points")) {
      hallado_alterno <- tipo_geom
    }
  }

  list(vect = NULL, hallado = hallado_alterno)
}

#' Leer un polígono desde un archivo Shapefile
#'
#' @param ruta Ruta normalizada al archivo `.shp`.
#'
#' @return Lista con `vect` (`SpatVector`) y `hallado`.
#' @noRd
leer_poligono_shp <- function(ruta) {
  error_danado <- function() {
    detener(
      paste0("El archivo shapefile est\u00e1 da\u00f1ado o incompleto: ", basename(ruta)),
      "Vuelve a copiar todos los archivos del shapefile (.shp, .shx, .dbf y .prj) o exp\u00f3rtalo de nuevo desde QGIS."
    )
  }

  tam_real <- file.info(ruta)$size
  if (is.na(tam_real) || tam_real < 100) {
    error_danado()
  }
  encabezado <- tryCatch(readBin(ruta, "raw", n = 100L), error = function(e) raw(0))
  if (length(encabezado) < 100L) {
    error_danado()
  }
  codigo_shp <- readBin(encabezado[1:4], "integer", n = 1L, size = 4L, endian = "big")
  tam_esperado <- readBin(encabezado[25:28], "integer", n = 1L, size = 4L, endian = "big") * 2
  if (is.na(codigo_shp) || codigo_shp != 9994L ||
      (!is.na(tam_esperado) && tam_esperado >= 100 && tam_real < tam_esperado)) {
    error_danado()
  }

  v_raw <- tryCatch(
    withCallingHandlers(
      terra::vect(ruta),
      warning = function(w) {
        if (grepl("GDAL error|corrupt|fread|unreadable|truncat", conditionMessage(w), ignore.case = TRUE)) {
          error_danado()
        }
      }
    ),
    error = function(e) {
      error_danado()
    }
  )

  list(vect = v_raw, hallado = terra::geomtype(v_raw))
}

#' Reparar polígonos con cruces conservando solo geometrías poligonales
#'
#' @param v Objeto `SpatVector` de polígonos.
#'
#' @return Objeto `SpatVector` válido de polígonos.
#' @noRd
reparar_poligonos_invalidos <- function(v) {
  validos <- terra::is.valid(v)
  if (all(validos)) {
    return(v)
  }

  partes <- vector("list", nrow(v))
  for (i in seq_len(nrow(v))) {
    vi <- v[i]
    if (!validos[i]) {
      vi <- terra::makeValid(vi)
    }
    if (identical(terra::geomtype(vi), "polygons") && nrow(vi) > 0L) {
      vacias <- terra::is.empty(vi)
      if (any(vacias)) {
        vi <- vi[!vacias]
      }
      if (nrow(vi) > 0L) {
        partes[[i]] <- vi
      }
    }
  }

  partes <- Filter(Negate(is.null), partes)
  avisar(
    "El pol\u00edgono ten\u00eda l\u00edneas que se cruzan y se repar\u00f3 autom\u00e1ticamente. ",
    "Revisa el resultado en QGIS."
  )

  if (length(partes) == 0L) {
    detener(
      "Al reparar los cruces del pol\u00edgono no quedaron pol\u00edgonos v\u00e1lidos",
      paste0(
        "Corrige la geometr\u00eda en QGIS ",
        "(Vectorial > Herramientas de geometr\u00eda > Corregir geometr\u00edas) y gu\u00e1rdala de nuevo."
      )
    )
  }

  if (length(partes) == 1L) {
    partes[[1L]]
  } else {
    do.call(rbind, partes)
  }
}

#' Convertir a UTF-8 solo los textos que no sean UTF-8 válido
#'
#' Revisa cada cadena con [base::validUTF8()] y convierte únicamente las que no
#' son UTF-8 válido desde `"latin1"` con [base::iconv()]. Los textos que ya son
#' UTF-8 válido no se modifican.
#'
#' @param x Vector de texto.
#'
#' @return Vector de texto en UTF-8 válido.
#' @noRd
asegurar_utf8 <- function(x) {
  if (!is.character(x) || length(x) == 0L) {
    return(x)
  }
  invalidos <- !is.na(x) & !validUTF8(x)
  if (any(invalidos)) {
    x[invalidos] <- iconv(x[invalidos], from = "latin1", to = "UTF-8")
  }
  x
}

#' Indicar si el texto WKT devuelto por `terra::crs()` carece de sistema de coordenadas real
#'
#' Con versiones antiguas de GDAL (por ejemplo 3.8), un archivo GeoPackage sin
#' sistema de coordenadas devuelve `ENGCRS["Undefined SRS", ...]` (o variantes
#' como `Undefined cartesian SRS` / `Undefined geographic SRS`) en lugar de una
#' cadena vacía, haciendo que el cálculo de superficie dé `Inf`. Esta función
#' trata esos textos como ausencia de sistema de coordenadas.
#'
#' @param crs_txt Cadena devuelta por `terra::crs()`.
#' @return `TRUE` si no hay un sistema de coordenadas válido; `FALSE` en caso
#'   contrario.
#' @noRd
crs_indefinido <- function(crs_txt) {
  if (is.null(crs_txt) || !is.character(crs_txt) || length(crs_txt) != 1L ||
      is.na(crs_txt)) {
    return(TRUE)
  }
  txt <- trimws(crs_txt)
  if (!nzchar(txt)) {
    return(TRUE)
  }
  grepl(
    "^\\s*(ENGCRS|LOCAL_CS|GEOGCRS|GEODCRS|GEOGCS)\\s*\\[\\s*\"Undefined(\\s+(cartesian|geographic))?\\s+SRS\"",
    txt,
    ignore.case = TRUE,
    perl = TRUE
  )
}
