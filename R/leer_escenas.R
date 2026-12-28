#' Abrir escenas Landsat y Sentinel-2 en reflectancia de superficie
#'
#' Abre una o varias escenas **Landsat 4, 5, 7, 8 y 9 (Collection 2, Level-2)**
#' y **Sentinel-2 Level-2A**, configura sus bandas en **reflectancia de
#' superficie** desde los metadatos originales y, si se indica un polígono,
#' recorta la ventana de lectura a la zona de estudio. El resultado es la
#' entrada de `calcular_indices()` y `combinar_bandas()`.
#'
#' **¿Qué es la reflectancia?** Es la proporción de luz solar que refleja cada
#' punto de la superficie terrestre en cada banda del sensor (normalmente un
#' valor entre `0` y `1`), ya corregida por el efecto de la atmósfera. Convertir
#' los números digitales crudos de la imagen a reflectancia permite comparar
#' fechas distintas y sensores distintos de forma consistente.
#'
#' **No mueve ni carga las imágenes en memoria.** `leer_escenas()` abre enlaces
#' directos a las bandas originales (incluso dentro de archivos `.tar` y `.zip`)
#' sin descomprimirlas ni copiar sus píxeles en la memoria RAM: los valores se
#' leen por bloques recién cuando otra función los necesita. Por esta razón:
#' - **No muevas, renombres ni borres** las carpetas o archivos comprimidos
#'   originales mientras estés trabajando con el objeto devuelto.
#' - **No guardes el resultado con `saveRDS()`**: los enlaces internos de
#'   `terra` a los archivos en disco no se conservan al cerrar R. Cuando vuelvas
#'   a abrir tu sesión, simplemente llama otra vez a `leer_escenas()`.
#'
#' **Tamaño al guardar en disco.** Con `guardar = TRUE` se escriben en disco las
#' bandas en reflectancia (en decimal de 32 bits, sin máscara de nubes) y las
#' capas de calidad aparte, listas para abrir en QGIS. Ten en cuenta que guardar
#' una escena Sentinel-2 completa **sin recortar con polígono** puede ocupar
#' alrededor de **2 GB** en disco.
#'
#' @param escenas Tabla devuelta por [buscar_escenas()], completa o filtrada.
#'   También acepta un vector de texto con una o varias rutas: una carpeta
#'   (llama internamente a [buscar_escenas()]), un archivo `.tar`, `.tar.gz`,
#'   `.tgz` o `.zip`, o un archivo `*_MTL.txt`.
#' @param poligono Zona de estudio opcional. Por defecto es `NULL` (abre la
#'   escena completa). Acepta el objeto `SpatVector` devuelto por
#'   [leer_poligono()] o la ruta en texto a un archivo `.shp`, `.kml`, `.kmz` o
#'   `.gpkg` (en cuyo caso llama a [leer_poligono()] uniendo todas las partes en
#'   una sola zona).
#' @param guardar Valor lógico. Por defecto es `FALSE`. Con `TRUE` escribe en
#'   disco los archivos GeoTIFF de reflectancia y calidad dentro de una carpeta
#'   `RES_REFLECTANCIA/`, sin sobrescribir archivos existentes.
#' @param carpeta_salida Ruta a la carpeta donde se creará `RES_REFLECTANCIA/`
#'   cuando `guardar = TRUE`. Por defecto es `NULL`, que usa la carpeta padre
#'   donde se ubica cada escena (`dirname(ruta)`), nunca dentro de la escena.
#'
#' @return Una lista de clase `"escenas"` (siempre lista, aunque contenga una
#'   sola escena), cuyos elementos llevan por nombre el identificador `escena` y
#'   son listas de clase `"escena"` con:
#'   - `refl`: lista con `r30` en Landsat, o con `r10` y `r20` en Sentinel-2
#'     (objetos `SpatRaster` en reflectancia, sin máscara de calidad).
#'   - `calidad`: `QA_PIXEL` en Landsat o `SCL` de 20 m en Sentinel-2, con sus
#'     valores originales.
#'   - `saturacion`: `QA_RADSAT` en Landsat con valores originales, o `NULL` en
#'     Sentinel-2.
#'   - `aerosol`: `SR_QA_AEROSOL` en OLI (valores originales),
#'     `SR_ATMOS_OPACITY * 0.001` en TM y ETM+, o `AOT / AOT_QUANTIFICATION_VALUE`
#'     de 20 m en Sentinel-2 (`NULL` con aviso si falta la opacidad o el AOT).
#'   - `poligono`: `SpatVector` reproyectado al sistema de coordenadas de la
#'     escena y recortado a su extensión, con la columna `id_unidad`; o `NULL`.
#'   - `meta`: lista con `escena`, `satelite`, `mision`, `grupo`, `fecha`,
#'     `zona`, `formato`, `ruta`, `nivel`, `linea_base`, `longitudes`,
#'     `area_poligono_ha`, `sufijo` (final del nombre de la carpeta de
#'     resultados) y la tabla `bandas` (`resolucion`, `nombre`, `codigo`,
#'     `escala`, `suma`, `ruta`).
#'
#' @export
#'
#' @examples
#' # Imágenes de ejemplo que vienen con el paquete
#' carpeta <- system.file("ejemplos", package = "Respectrales")
#' tabla <- buscar_escenas(carpeta)
#'
#' # Abrir todas, completas
#' todas <- leer_escenas(tabla)
#' todas
#'
#' # Abrir solo la Landsat 8, recortada a dos zonas
#' zonas <- leer_poligono(file.path(carpeta, "zonas.gpkg"), campo_id = "nombre")
#' esc <- leer_escenas(tabla[tabla$mision == "L8", ], poligono = zonas)
#' esc
#'
#' # Ver la banda del infrarrojo cercano en reflectancia
#' terra::plot(esc[[1]]$refl$r30$nir)
#' terra::lines(esc[[1]]$poligono)
#'
#' \dontrun{
#' # Con tu imagen, sin descomprimirla, y guardando la reflectancia para QGIS
#' leer_escenas(
#'   "C:/imagenes/S2B_MSIL2A_20240505_T14QMH.zip",
#'   poligono = "C:/proyecto/area_estudio.gpkg",
#'   guardar = TRUE,
#'   carpeta_salida = "C:/resultados"
#' )
#' }
leer_escenas <- function(escenas, poligono = NULL, guardar = FALSE,
                         carpeta_salida = NULL) {
  if (missing(escenas)) {
    detener_argumento_obligatorio(
      funcion   = "leer_escenas",
      que_falta = "Falta indicar 'escenas' (la tabla de buscar_escenas() o la ruta a las im\u00e1genes).",
      ejemplo   = "leer_escenas(\"C:/imagenes\")"
    )
  }

  prev_gzip <- unname(terra::getGDALconfig("CPL_VSIL_GZIP_WRITE_PROPERTIES"))[1L]
  se_abrio_tar_gz <- FALSE
  terra::setGDALconfig("CPL_VSIL_GZIP_WRITE_PROPERTIES", "NO")
  on.exit({
    # Si se abrio algun .tar.gz o .tgz, CPL_VSIL_GZIP_WRITE_PROPERTIES se deja
    # en "NO" el resto de la sesion: las bandas quedan abiertas de forma
    # perezosa (/vsitar/) y sus pixeles se leen despues de salir de
    # leer_escenas(); si se restaurara el valor anterior, GDAL crearia un
    # archivo auxiliar .tar.gz.properties junto al archivo original del usuario.
    if (!se_abrio_tar_gz) {
      terra::setGDALconfig("CPL_VSIL_GZIP_WRITE_PROPERTIES", prev_gzip)
    }
  }, add = TRUE)

  if (is.character(escenas) && any(!is.na(escenas) & es_tar_gz(trimws(escenas)))) {
    se_abrio_tar_gz <- TRUE
  }

  validar_argumentos_guardar(guardar = guardar, carpeta_salida = carpeta_salida)
  pol_info <- resolver_poligono_entrada(poligono)

  cache_tar <- new.env(parent = emptyenv())
  cache_zip <- new.env(parent = emptyenv())
  cache_mtl <- new.env(parent = emptyenv())

  entrada <- resolver_entrada_escenas(
    escenas   = escenas,
    cache_tar = cache_tar,
    cache_zip = cache_zip,
    cache_mtl = cache_mtl
  )

  tabla <- entrada$tabla
  if (any(tabla$formato == "tar.gz" | es_tar_gz(tabla$ruta))) {
    se_abrio_tar_gz <- TRUE
  }
  es_lote <- isTRUE(entrada$multiple_solicitud) || nrow(tabla) > 1L
  n_total <- nrow(tabla)

  abiertas <- list()
  nombres_abiertas <- character(0)

  for (i in seq_len(n_total)) {
    fila <- tabla[i, , drop = FALSE]
    pct <- as.integer(round(100 * i / n_total))
    nombre_avance <- basename(fila$ruta)
    if (!nzchar(nombre_avance)) {
      nombre_avance <- fila$escena
    }
    informar("Abriendo ", i, " de ", n_total, " (", pct, " %): ", nombre_avance)

    esc_obj <- if (es_lote) {
      tryCatch(
        abrir_y_guardar_fila(
          fila           = fila,
          pol_info       = pol_info,
          guardar        = guardar,
          carpeta_salida = carpeta_salida,
          cache_tar      = cache_tar,
          cache_zip      = cache_zip,
          cache_mtl      = cache_mtl
        ),
        error = function(e) {
          avisar(
            "No se pudo abrir la escena ", fila$escena,
            " (", basename(fila$ruta), "): ", conditionMessage(e)
          )
          NULL
        }
      )
    } else {
      abrir_y_guardar_fila(
        fila           = fila,
        pol_info       = pol_info,
        guardar        = guardar,
        carpeta_salida = carpeta_salida,
        cache_tar      = cache_tar,
        cache_zip      = cache_zip,
        cache_mtl      = cache_mtl
      )
    }

    if (!is.null(esc_obj)) {
      abiertas[[length(abiertas) + 1L]] <- esc_obj
      nombres_abiertas <- c(nombres_abiertas, esc_obj$meta$escena)
    }
  }

  if (!length(abiertas)) {
    detener(
      "Fallaron todas las escenas solicitadas y no se pudo abrir ninguna.",
      "Revisa los avisos anteriores para corregir los archivos o el pol\u00edgono."
    )
  }

  names(abiertas) <- nombres_abiertas
  structure(abiertas, class = "escenas")
}

#' Mostrar un resumen compacto de un objeto de clase `escenas`
#'
#' Imprime una línea por escena con su número, fecha, misión, zona, resolución
#' disponible y si está recortada a un polígono.
#'
#' @param x Objeto de clase `"escenas"` devuelto por [leer_escenas()].
#' @param ... Argumentos adicionales (sin uso, por compatibilidad con [base::print()]).
#'
#' @return Devuelve `x` de forma invisible.
#' @export
print.escenas <- function(x, ...) {
  n <- length(x)
  etiqueta <- if (n == 1L) "1 escena abierta" else paste0(n, " escenas abiertas")
  cat(etiqueta, ":\n", sep = "")

  for (i in seq_len(n)) {
    esc <- x[[i]]
    m <- esc$meta
    fecha_txt <- if (inherits(m$fecha, "Date") && !is.na(m$fecha)) {
      format(m$fecha, "%Y-%m-%d")
    } else {
      as.character(m$fecha)
    }
    zona_txt <- if (is.null(m$zona) || is.na(m$zona) || !nzchar(m$zona)) {
      "sin zona"
    } else {
      m$zona
    }
    res_vals <- sort(unique(as.integer(m$bandas$resolucion)))
    res_txt <- if (length(res_vals) > 1L) {
      paste0(paste(res_vals, collapse = " y "), " m")
    } else if (length(res_vals) == 1L) {
      paste0(res_vals, " m")
    } else {
      "sin resoluci\u00f3n"
    }
    rec_txt <- if (!is.null(esc$poligono)) {
      if (puntero_terra_otra_sesion(esc$poligono)) {
        "recortada (otra sesi\u00f3n)"
      } else {
        nz <- nrow(esc$poligono)
        z_etq <- if (nz == 1L) "1 zona" else paste0(nz, " zonas")
        paste0("recortada (", z_etq, ")")
      }
    } else {
      "sin recortar"
    }
    cat(
      sprintf(
        "  [%d] %s | %s | %s | %s | %s\n",
        i, fecha_txt, m$mision, zona_txt, res_txt, rec_txt
      ),
      sep = ""
    )
  }

  invisible(x)
}

#' Extraer un subconjunto de escenas conservando la clase `escenas`
#'
#' Permite seleccionar una o varias escenas abiertas con corchetes simples
#' (por ejemplo `todas[1:3]`, `todas[-1]` o `todas["escena"]`) manteniendo la
#' clase `"escenas"` y su impresión resumida.
#'
#' @param x Objeto de clase `"escenas"` devuelto por [leer_escenas()].
#' @param i Índices enteros, lógicos o nombres de las escenas a extraer.
#'
#' @return Un objeto de clase `"escenas"` con los elementos seleccionados.
#' @export
`[.escenas` <- function(x, i) {
  if (missing(i)) {
    return(x)
  }
  sub <- unclass(x)[i]
  if (all(vapply(sub, inherits, logical(1), what = "escena"))) {
    structure(sub, class = "escenas")
  } else {
    sub
  }
}

#' Validar los argumentos `guardar` y `carpeta_salida`
#'
#' @param guardar Lógico.
#' @param carpeta_salida `NULL` o ruta de carpeta.
#' @return `NULL` invisible.
#' @noRd
validar_argumentos_guardar <- function(guardar, carpeta_salida) {
  if (!is.logical(guardar) || length(guardar) != 1L || is.na(guardar)) {
    detener(
      "El argumento 'guardar' debe ser TRUE o FALSE.",
      "Usa guardar = FALSE para solo abrir las escenas o guardar = TRUE para escribir los GeoTIFF."
    )
  }

  if (!is.null(carpeta_salida)) {
    if (!is.character(carpeta_salida) || length(carpeta_salida) != 1L ||
        is.na(carpeta_salida) || !nzchar(trimws(carpeta_salida))) {
      detener(
        "El argumento 'carpeta_salida' debe ser NULL o una sola ruta de carpeta.",
        "Indica una ruta de carpeta v\u00e1lida o deja carpeta_salida = NULL."
      )
    }
    if (file.exists(carpeta_salida) && !dir.exists(carpeta_salida)) {
      detener(
        paste0("La ruta indicada en 'carpeta_salida' es un archivo, no una carpeta: ", carpeta_salida, "."),
        "Indica una carpeta donde guardar los resultados."
      )
    }
  }

  invisible(NULL)
}

#' Construir un sufijo corto y seguro a partir de la ruta de un polígono
#'
#' @param ruta_poligono Ruta al archivo del polígono.
#' @param max_chars Longitud máxima del nombre limpio (por defecto `15L`).
#' @return Cadena como `"_mi_zona"` o `""` si está vacía.
#' @noRd
sufijo_poligono_corto <- function(ruta_poligono, max_chars = 15L) {
  if (is.na(ruta_poligono) || !nzchar(ruta_poligono)) {
    return("")
  }
  sin_ext <- sub("[.][^.]*$", "", basename(ruta_poligono))
  s <- gsub("[^A-Za-z0-9_-]", "_", sin_ext)
  s <- sub("^_+|_+$", "", substr(s, 1L, max_chars))
  if (nzchar(s)) paste0("_", s) else "_pol"
}

#' Validar y resolver el argumento `poligono` de `leer_escenas()`
#'
#' @param poligono `NULL`, ruta de archivo o `SpatVector` de `leer_poligono()`.
#' @return Lista con `vect` (`SpatVector` o `NULL`) y `sufijo` (cadena).
#' @noRd
resolver_poligono_entrada <- function(poligono) {
  if (is.null(poligono)) {
    return(list(vect = NULL, sufijo = ""))
  }

  if (is.character(poligono)) {
    if (length(poligono) != 1L || is.na(poligono) || !nzchar(trimws(poligono))) {
      detener(
        "Si 'poligono' es texto, debe ser la ruta a un solo archivo.",
        "Indica la ruta a un archivo .shp, .kml, .kmz o .gpkg, o el resultado de leer_poligono()."
      )
    }
    v <- leer_poligono(poligono, campo_id = NULL)
    return(list(
      vect   = v,
      sufijo = sufijo_poligono_corto(poligono, 15L)
    ))
  }

  if (inherits(poligono, "SpatVector")) {
    if (!("id_unidad" %in% names(poligono))) {
      detener(
        "El objeto SpatVector entregado en 'poligono' no tiene la columna 'id_unidad'.",
        "Usa leer_poligono() para leer y preparar el archivo del pol\u00edgono."
      )
    }
    if (nrow(poligono) == 0L || !identical(terra::geomtype(poligono), "polygons")) {
      detener(
        "El objeto SpatVector entregado en 'poligono' no contiene pol\u00edgonos v\u00e1lidos.",
        "Usa leer_poligono() sobre un archivo que contenga pol\u00edgonos."
      )
    }
    crs_pol <- terra::crs(poligono)
    if (crs_indefinido(crs_pol)) {
      detener(
        "El pol\u00edgono no tiene sistema de coordenadas.",
        "Usa leer_poligono() sobre un archivo con sistema de coordenadas definido."
      )
    }
    return(list(
      vect   = poligono[, "id_unidad"],
      sufijo = "_recorte"
    ))
  }

  detener(
    "No entend\u00ed el valor de 'poligono'.",
    "Usa NULL, el resultado de leer_poligono() o la ruta a un archivo .shp, .kml, .kmz o .gpkg."
  )
}

#' Ejecutar una inspección capturando avisos para convertirlos en motivo de error
#'
#' @param expr Expresión a evaluar.
#' @return Lista con `valor` y `avisos`.
#' @noRd
evaluar_capturando_avisos <- function(expr) {
  avisos <- character(0)
  val <- withCallingHandlers(
    expr,
    warning = function(w) {
      avisos <<- c(avisos, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  list(valor = val, avisos = avisos)
}

#' Leer y almacenar en caché los XML y listado interno de un `.zip` Sentinel-2
#'
#' @param ruta_zip Ruta normalizada al archivo `.zip`.
#' @return Lista con `internos`, `xmls` (lista de `ruta_interna` y `texto`) y
#'   `tiene_1c`, o `NULL` si el `.zip` está dañado.
#' @noRd
leer_info_zip_s2 <- function(ruta_zip) {
  info <- tryCatch(
    suppressWarnings(utils::unzip(ruta_zip, list = TRUE)),
    error = function(e) NULL
  )
  if (is.null(info) || !is.data.frame(info) || !nrow(info)) {
    return(NULL)
  }

  internos <- info$Name
  xmls_2a <- internos[grepl("(^|/)MTD_MSIL2A[.]xml$", internos, ignore.case = TRUE)]
  tiene_1c <- any(grepl("(^|/)MTD_MSIL1C[.]xml$", internos, ignore.case = TRUE))

  xmls <- list()
  for (x_in in xmls_2a) {
    txt <- leer_xml_en_zip(ruta_zip, x_in)
    if (!is.null(txt)) {
      xmls[[length(xmls) + 1L]] <- list(
        ruta_interna = x_in,
        texto        = txt
      )
    }
  }

  list(
    internos  = internos,
    xmls_2a   = xmls_2a,
    xmls      = xmls,
    tiene_1c  = tiene_1c
  )
}

#' Convertir filas de una tabla de `buscar_escenas()` en candidatos para deduplicar
#'
#' @param tabla `data.frame` de `buscar_escenas()`.
#' @return Lista de candidatos compatibles con `deduplicar_y_ordenar_escenas()`.
#' @noRd
tabla_a_candidatos <- function(tabla) {
  if (!nrow(tabla)) {
    return(list())
  }
  out <- vector("list", nrow(tabla))
  for (i in seq_len(nrow(tabla))) {
    fmt <- as.character(tabla$formato[i])
    prio <- switch(fmt, carpeta = 1L, tar = 2L, zip = 2L, "tar.gz" = 3L, 4L)
    out[[i]] <- list(
      fecha     = tabla$fecha[i],
      mision    = as.character(tabla$mision[i]),
      grupo     = as.character(tabla$grupo[i]),
      zona      = as.character(tabla$zona[i]),
      escena    = as.character(tabla$escena[i]),
      formato   = fmt,
      prioridad = prio,
      ruta      = normalizePath(as.character(tabla$ruta[i]), winslash = "/", mustWork = FALSE)
    )
  }
  out
}

#' Normalizar y validar el argumento `escenas` (tabla o rutas)
#'
#' @param escenas Tabla de `buscar_escenas()` o vector de rutas.
#' @param cache_tar Entorno de caché para lecturas únicas de `.tar`.
#' @param cache_zip Entorno de caché para lecturas únicas de `.zip`.
#' @param cache_mtl Entorno de caché para archivos `*_MTL.txt` sueltos.
#' @return Lista con `tabla` y `multiple_solicitud`.
#' @noRd
resolver_entrada_escenas <- function(escenas, cache_tar, cache_zip, cache_mtl) {
  if (missing(escenas) || is.null(escenas)) {
    detener(
      "Debes indicar qu\u00e9 escenas deseas abrir en 'escenas'.",
      "Pasa la tabla de buscar_escenas() o la ruta de una carpeta o archivo (.tar, .tar.gz, .tgz, .zip o *_MTL.txt)."
    )
  }

  if (is.data.frame(escenas)) {
    cols_req <- c("fecha", "satelite", "mision", "grupo", "zona", "escena", "formato", "ruta")
    faltan <- setdiff(cols_req, names(escenas))
    if (length(faltan) > 0L) {
      detener(
        paste0(
          "A la tabla de 'escenas' le faltan columnas requeridas: ",
          paste(faltan, collapse = ", "), "."
        ),
        "Usa la tabla devuelta por buscar_escenas()."
      )
    }
    if (nrow(escenas) == 0L) {
      detener(
        "La tabla de 'escenas' est\u00e1 vac\u00eda (0 filas).",
        "Revisa la carpeta o los filtros usados en buscar_escenas()."
      )
    }

    tb <- escenas
    if (!inherits(tb$fecha, "Date")) {
      tb$fecha <- suppressWarnings(as.Date(as.character(tb$fecha), format = "%Y-%m-%d"))
    }
    if (anyNA(tb$fecha) || anyNA(tb$ruta) || any(!nzchar(trimws(as.character(tb$ruta))))) {
      detener(
        "La tabla de 'escenas' contiene fechas o rutas inv\u00e1lidas.",
        "Genera la tabla nuevamente con buscar_escenas()."
      )
    }
    tb$ruta <- normalizePath(as.character(tb$ruta), winslash = "/", mustWork = FALSE)

    return(list(
      tabla              = tb,
      multiple_solicitud = nrow(tb) > 1L
    ))
  }

  if (!is.character(escenas)) {
    detener(
      "El argumento 'escenas' debe ser la tabla de buscar_escenas() o un vector de rutas de texto.",
      "Usa buscar_escenas() o indica rutas a carpetas o archivos de escenas."
    )
  }

  if (length(escenas) == 0L || anyNA(escenas) || any(!nzchar(trimws(escenas)))) {
    detener(
      "El argumento 'escenas' contiene rutas vac\u00edas o NA.",
      "Indica una o varias rutas v\u00e1lidas a carpetas o archivos de escenas."
    )
  }

  multiple_solicitud <- length(escenas) > 1L
  candidatos <- list()

  registrar_fallo <- function(etiqueta, problema, solucion = NULL) {
    if (multiple_solicitud) {
      msg <- if (!is.null(solucion) && nzchar(solucion)) {
        sep <- if (grepl("[.!?:]$", problema)) " " else ". "
        paste0(problema, sep, solucion)
      } else {
        problema
      }
      avisar("No se pudo abrir ", etiqueta, ": ", msg)
      return(invisible(NULL))
    }
    detener(problema, solucion)
  }

  for (ruta_cruda in escenas) {
    p <- trimws(ruta_cruda)
    if (dir.exists(p)) {
      tb_dir <- buscar_escenas(p)
      if (nrow(tb_dir) == 0L) {
        registrar_fallo(
          p,
          paste0("No encontr\u00e9 escenas Landsat ni Sentinel-2 v\u00e1lidas en la carpeta ", p),
          "Revisa que la carpeta tenga archivos .zip, .tar, .tar.gz o carpetas de escenas."
        )
      } else {
        candidatos <- c(candidatos, tabla_a_candidatos(tb_dir))
      }
      next
    }

    if (!file.exists(p)) {
      registrar_fallo(
        p,
        paste0("No encontr\u00e9 el archivo o carpeta: ", p),
        "Revisa que la ruta y el nombre del archivo est\u00e9n bien escritos."
      )
      next
    }

    p_norm <- normalizePath(p, winslash = "/", mustWork = TRUE)
    nom <- basename(p_norm)

    if (grepl("_MTL[.]txt$", nom, ignore.case = TRUE)) {
      lineas <- tryCatch(
        readLines(p_norm, warn = FALSE, encoding = "UTF-8"),
        error = function(e) NULL
      )
      if (is.null(lineas) || !length(lineas)) {
        registrar_fallo(
          nom,
          paste0("El archivo MTL est\u00e1 da\u00f1ado o vac\u00edo: ", nom),
          "Usa el archivo _MTL.txt original de la descarga."
        )
        next
      }
      ev <- evaluar_capturando_avisos(
        inspeccionar_mtl_landsat(
          lineas_mtl     = lineas,
          formato        = "carpeta",
          ruta_entrada   = dirname(p_norm),
          nombre_visible = nom
        )
      )
      if (is.null(ev$valor)) {
        motivo <- if (length(ev$avisos)) ev$avisos[1L] else paste0("El archivo ", nom, " no es un MTL v\u00e1lido de Landsat Collection 2 Level-2.")
        registrar_fallo(nom, motivo)
        next
      }
      for (av in ev$avisos) {
        avisar(av)
      }
      clave_mtl <- paste0(ev$valor$ruta, "::", ev$valor$escena)
      cache_mtl[[clave_mtl]] <- list(ruta_mtl = p_norm, lineas = lineas)
      candidatos[[length(candidatos) + 1L]] <- ev$valor
      next
    }

    if (es_tar_landsat(nom)) {
      es_gz <- es_tar_gz(p_norm)
      info_tar <- leer_mtls_desde_tar(p_norm, es_gz = es_gz, incluir_archivos = TRUE)
      if (is.null(info_tar)) {
        registrar_fallo(
          nom,
          paste0("El archivo comprimido est\u00e1 da\u00f1ado o incompleto: ", nom),
          "Revisa que la descarga est\u00e9 completa."
        )
        next
      }
      if (!length(info_tar$mtls)) {
        registrar_fallo(
          nom,
          paste0("El archivo ", nom, " no contiene metadatos *_MTL.txt de Landsat"),
          "Usa un archivo .tar original de Landsat Collection 2 Level-2."
        )
        next
      }
      cache_tar[[p_norm]] <- info_tar
      fmt <- if (es_gz) "tar.gz" else "tar"
      hallados_tar <- 0L
      ultimo_aviso <- NULL

      for (m_item in info_tar$mtls) {
        if (!length(m_item$lineas)) {
          next
        }
        ev <- evaluar_capturando_avisos(
          inspeccionar_mtl_landsat(
            lineas_mtl     = m_item$lineas,
            formato        = fmt,
            ruta_entrada   = p_norm,
            nombre_visible = nom
          )
        )
        if (!is.null(ev$valor)) {
          for (av in ev$avisos) {
            avisar(av)
          }
          candidatos[[length(candidatos) + 1L]] <- ev$valor
          hallados_tar <- hallados_tar + 1L
        } else if (length(ev$avisos)) {
          ultimo_aviso <- ev$avisos[1L]
        }
      }

      if (hallados_tar == 0L) {
        motivo <- if (!is.null(ultimo_aviso)) ultimo_aviso else paste0("El archivo ", nom, " no contiene escenas Landsat Collection 2 Level-2 v\u00e1lidas.")
        registrar_fallo(nom, motivo)
      }
      next
    }

    if (grepl("[.]zip$", nom, ignore.case = TRUE)) {
      info_z <- leer_info_zip_s2(p_norm)
      if (is.null(info_z)) {
        registrar_fallo(
          nom,
          paste0("El archivo .zip est\u00e1 da\u00f1ado o incompleto: ", nom),
          "Revisa que la descarga del archivo .zip est\u00e9 completa."
        )
        next
      }
      if (info_z$tiene_1c && !length(info_z$xmls_2a)) {
        registrar_fallo(
          nom,
          paste0(nom, " es un producto Sentinel-2 Level-1C (sin correcci\u00f3n atmosf\u00e9rica)"),
          "Descarga el producto Sentinel-2 Level-2A."
        )
        next
      }
      if (!length(info_z$xmls_2a)) {
        registrar_fallo(
          nom,
          paste0("El archivo ", nom, " no contiene metadatos MTD_MSIL2A.xml de Sentinel-2 Level-2A"),
          "Usa un archivo .zip original de Sentinel-2 Level-2A."
        )
        next
      }
      if (!length(info_z$xmls)) {
        registrar_fallo(
          nom,
          paste0("No se pudo leer MTD_MSIL2A.xml dentro de ", nom),
          "Revisa que el archivo .zip no est\u00e9 da\u00f1ado."
        )
        next
      }
      cache_zip[[p_norm]] <- info_z
      hallados_zip <- 0L
      ultimo_aviso_z <- NULL

      for (x_item in info_z$xmls) {
        ev <- evaluar_capturando_avisos(
          inspeccionar_xml_s2(
            xml            = x_item$texto,
            formato        = "zip",
            ruta_entrada   = p_norm,
            nombre_visible = nom,
            internos_zip   = info_z$internos
          )
        )
        if (!is.null(ev$valor)) {
          for (av in ev$avisos) {
            avisar(av)
          }
          candidatos[[length(candidatos) + 1L]] <- ev$valor
          hallados_zip <- hallados_zip + 1L
        } else if (length(ev$avisos)) {
          ultimo_aviso_z <- ev$avisos[1L]
        }
      }

      if (hallados_zip == 0L) {
        motivo <- if (!is.null(ultimo_aviso_z)) ultimo_aviso_z else paste0("El archivo ", nom, " no contiene una escena Sentinel-2 Level-2A v\u00e1lida.")
        registrar_fallo(nom, motivo)
      }
      next
    }

    registrar_fallo(
      nom,
      paste0("El formato del archivo no se admite en 'escenas': ", nom),
      "Indica una carpeta, un archivo .tar, .tar.gz, .tgz, .zip o un archivo *_MTL.txt."
    )
  }

  tabla <- deduplicar_y_ordenar_escenas(candidatos)
  if (nrow(tabla) == 0L) {
    detener(
      "Fallaron todas las rutas indicadas y no se encontr\u00f3 ninguna escena v\u00e1lida.",
      "Revisa los avisos anteriores y verifica tus archivos de entrada."
    )
  }

  list(
    tabla              = tabla,
    multiple_solicitud = multiple_solicitud || nrow(tabla) > 1L
  )
}

#' Abrir una fila de la tabla de escenas y opcionalmente guardar sus GeoTIFF
#'
#' @noRd
abrir_y_guardar_fila <- function(fila, pol_info, guardar, carpeta_salida,
                                 cache_tar, cache_zip, cache_mtl) {
  grupo <- as.character(fila$grupo[1L])
  esc <- if (identical(grupo, "S2")) {
    abrir_una_escena_s2(
      fila      = fila,
      pol_info  = pol_info,
      cache_zip = cache_zip
    )
  } else if (grupo %in% c("TM", "ETM", "OLI")) {
    abrir_una_escena_landsat(
      fila      = fila,
      pol_info  = pol_info,
      cache_tar = cache_tar,
      cache_mtl = cache_mtl
    )
  } else {
    detener(
      paste0("El grupo de sensor \"", grupo, "\" no es compatible."),
      "Usa escenas Landsat (TM, ETM+, OLI) o Sentinel-2 (S2)."
    )
  }

  if (isTRUE(guardar)) {
    guardar_escena_disco(
      esc            = esc,
      sufijo_pol     = pol_info$sufijo,
      carpeta_salida = carpeta_salida
    )
  }

  esc
}

#' Abrir un archivo ráster individual (en disco, `/vsitar/` o `/vsizip/`) sin cargar píxeles
#'
#' @param ruta_gdal Ruta al archivo o ruta virtual GDAL.
#' @param etiqueta Descripción legible para mensajes de error.
#' @return Objeto `SpatRaster`.
#' @noRd
abrir_raster_virtual <- function(ruta_gdal, etiqueta) {
  tryCatch(
    suppressWarnings(terra::rast(ruta_gdal)),
    error = function(e) {
      detener(
        paste0("No se pudo abrir ", etiqueta, " (", basename(ruta_gdal), "): el archivo est\u00e1 da\u00f1ado o no es un r\u00e1ster v\u00e1lido."),
        "Usa los archivos originales completos de la descarga."
      )
    }
  )
}

#' Validar que una banda abierta sea original, proyectada, de una capa y alineada
#'
#' @param r `SpatRaster` recién abierto.
#' @param ref `SpatRaster` de referencia de la misma resolución.
#' @param res_esperada Resolución esperada en metros (`10`, `20` o `30`).
#' @param etiqueta Nombre legible de la banda para mensajes de error.
#' @return `TRUE` invisible.
#' @noRd
validar_banda_original <- function(r, ref, res_esperada, etiqueta) {
  sc <- terra::scoff(r)
  crs_r <- terra::crs(r)

  if (terra::nlyr(r) != 1L) {
    detener(
      paste0(etiqueta, " tiene ", terra::nlyr(r), " capas en lugar de 1."),
      "Usa las bandas originales de la descarga, sin apilar ni modificar."
    )
  }
  if (is.na(crs_r) || !nzchar(crs_r) || isTRUE(terra::is.lonlat(r))) {
    detener(
      paste0(etiqueta, " no tiene un sistema de coordenadas proyectado en metros."),
      "Usa las bandas originales de la descarga, sin reproyectar a latitud/longitud."
    )
  }
  if (any(abs(terra::res(r) - res_esperada) > 1e-6)) {
    detener(
      paste0(
        etiqueta, " no tiene la resoluci\u00f3n esperada de ", res_esperada,
        " m (tiene ", paste(format(terra::res(r)), collapse = " x "), " m)."
      ),
      "Usa los archivos originales del producto, sin remuestrear."
    )
  }
  if (!terra::compareGeom(r, ref, stopOnError = FALSE)) {
    detener(
      paste0(etiqueta, " est\u00e1 desalineada respecto a las dem\u00e1s bandas de ", res_esperada, " m."),
      "Usa las bandas originales de la misma escena, sin recortar por separado."
    )
  }
  if (any(!is.finite(sc)) || any(sc[, 1L] != 1 | sc[, 2L] != 0)) {
    detener(
      paste0(etiqueta, " ya trae escala o desplazamiento propios grabados en el archivo."),
      "Usa las bandas originales de la descarga, sin preprocesar."
    )
  }

  invisible(TRUE)
}

#' Verificar sin cargar píxeles en memoria si una zona contiene el centro de algún píxel
#'
#' Primero revisa si el centro del píxel donde cae un punto interior de la zona
#' (`terra::centroids(inside = TRUE)`) está dentro de la zona. Solo si no lo
#' está, rasteriza el recorte de esa zona en un archivo temporal (`INT1U`) que
#' se borra al salir y consulta `terra::global(..., "max")` sin usar
#' `terra::values()`.
#'
#' @param pol_zona `SpatVector` de una sola fila (una zona).
#' @param plantilla_res `SpatRaster` vacío de la resolución evaluada.
#' @return `TRUE` si la zona contiene al menos un centro de píxel; `FALSE` en caso contrario.
#' @noRd
zona_contiene_centro_pixel <- function(pol_zona, plantilla_res) {
  pt_int <- terra::centroids(pol_zona, inside = TRUE)
  xy_int <- terra::crds(pt_int)
  if (nrow(xy_int) > 0L) {
    celda <- terra::cellFromXY(plantilla_res, xy_int[1L, , drop = FALSE])
    if (!is.na(celda[1L])) {
      xy_centro <- terra::xyFromCell(plantilla_res, celda[1L])
      pt_centro <- terra::vect(
        xy_centro,
        type = "points",
        crs  = terra::crs(plantilla_res)
      )
      if (isTRUE(terra::is.related(pt_centro, pol_zona, "within")[1L])) {
        return(TRUE)
      }
    }
  }

  pl_i <- terra::crop(plantilla_res, terra::ext(pol_zona), snap = "out")
  f_tmp <- tempfile(pattern = "centros_pol_", fileext = ".tif")
  on.exit(unlink(f_tmp, force = TRUE), add = TRUE)

  rz_i <- terra::rasterize(
    pol_zona,
    pl_i,
    field      = 1L,
    background = 0L,
    touches    = FALSE,
    filename   = f_tmp,
    overwrite  = TRUE,
    wopt       = list(datatype = "INT1U", progress = 0)
  )
  max_val <- terra::global(rz_i, "max", na.rm = TRUE)[1L, 1L]
  isTRUE(is.finite(max_val) && max_val >= 1)
}

#' Reproyectar, recortar y verificar centros de píxel del polígono frente a una escena
#'
#' @param pol_entrada `SpatVector` validado con columna `id_unidad`.
#' @param plantillas Lista nombrada de plantillas vacías (`terra::rast(banda)`)
#'   por resolución (por ejemplo `list("30" = ...)` o `list("10" = ..., "20" = ...)`).
#' @param escena_id Identificador de la escena para los mensajes.
#' @return Lista con `poligono`, `area_total_ha` y `extensiones` (lista nombrada de `SpatExtent`).
#' @noRd
preparar_poligono_escena <- function(pol_entrada, plantillas, escena_id) {
  ref_pl <- plantillas[[1L]]
  pol_proy <- terra::project(pol_entrada, terra::crs(ref_pl))

  areas_orig <- terra::expanse(pol_proy, unit = "ha")
  area_total_ha <- sum(areas_orig, na.rm = TRUE)
  ids_orig <- as.character(as.data.frame(pol_proy)$id_unidad)

  pol_rec <- tryCatch(
    terra::crop(pol_proy, terra::ext(ref_pl)),
    error = function(e) NULL
  )

  if (!is.null(pol_rec) && nrow(pol_rec) > 0L) {
    vacias <- terra::is.empty(pol_rec)
    if (any(vacias)) {
      pol_rec <- pol_rec[!vacias]
    }
    if (nrow(pol_rec) > 0L && identical(terra::geomtype(pol_rec), "polygons")) {
      areas_rec <- terra::expanse(pol_rec, unit = "ha")
      pol_rec <- pol_rec[areas_rec > 0]
    } else {
      pol_rec <- NULL
    }
  }

  if (is.null(pol_rec) || nrow(pol_rec) == 0L ||
      sum(terra::expanse(pol_rec, unit = "ha"), na.rm = TRUE) <= 0) {
    detener(
      paste0("El pol\u00edgono no toca la extensi\u00f3n de la escena ", escena_id, "."),
      "Revisa en QGIS que el pol\u00edgono coincida con la ubicaci\u00f3n de la imagen."
    )
  }

  ids_rec <- as.character(as.data.frame(pol_rec)$id_unidad)
  ids_fuera <- setdiff(ids_orig, ids_rec)
  if (length(ids_fuera) > 0L) {
    avisar(
      "En la escena ", escena_id, ", quedaron fuera de la imagen y se quitaron las zonas: ",
      paste(ids_fuera, collapse = ", "), "."
    )
  }

  area_cubierta_ha <- sum(terra::expanse(pol_rec, unit = "ha"), na.rm = TRUE)
  if (area_total_ha > 0 && ((area_total_ha - area_cubierta_ha) / area_total_ha) > 0.001) {
    avisar(
      "En la escena ", escena_id,
      ", m\u00e1s del 0.1 % del pol\u00edgono queda fuera de la imagen; solo se usa la parte cubierta."
    )
  }

  extensiones <- list()
  n_zonas_rec <- nrow(pol_rec)
  centros_por_res <- list()

  for (m in names(plantillas)) {
    pl_m <- terra::crop(plantillas[[m]], terra::ext(pol_rec), snap = "out")
    extensiones[[m]] <- terra::ext(pl_m)

    tiene_centro <- logical(n_zonas_rec)
    for (i in seq_len(n_zonas_rec)) {
      tiene_centro[i] <- zona_contiene_centro_pixel(pol_rec[i], pl_m)
    }
    centros_por_res[[m]] <- tiene_centro
  }

  alguna_res_con_centro <- any(vapply(centros_por_res, any, logical(1)))
  if (!alguna_res_con_centro) {
    m_ref <- names(plantillas)[1L]
    detener(
      paste0(
        "El pol\u00edgono no contiene el centro de ning\u00fan p\u00edxel de ",
        m_ref, " m en la escena ", escena_id, "."
      ),
      "Usa un pol\u00edgono m\u00e1s grande que el tama\u00f1o de p\u00edxel de la imagen."
    )
  }

  for (m in names(plantillas)) {
    tiene_centro <- centros_por_res[[m]]
    if (any(!tiene_centro)) {
      zonas_peq <- ids_rec[!tiene_centro]
      avisar(
        "En la escena ", escena_id,
        ", las siguientes zonas no contienen el centro de ning\u00fan p\u00edxel de ",
        m, " m: ", paste(zonas_peq, collapse = ", "), "."
      )
    }
  }

  list(
    poligono      = pol_rec,
    area_total_ha = area_total_ha,
    extensiones   = extensiones
  )
}

#' Elegir las líneas del MTL correspondiente a una escena en carpeta o `.tar`
#'
#' @noRd
obtener_mtl_landsat <- function(fila, cache_tar, cache_mtl) {
  ruta_norm <- normalizePath(as.character(fila$ruta[1L]), winslash = "/", mustWork = FALSE)
  escena_id <- as.character(fila$escena[1L])
  formato <- as.character(fila$formato[1L])

  if (identical(formato, "carpeta")) {
    if (!dir.exists(ruta_norm)) {
      detener(
        paste0("La carpeta de la escena no existe: ", ruta_norm, "."),
        "Verifica que la carpeta original no se haya movido ni borrado."
      )
    }
    clave_mtl <- paste0(ruta_norm, "::", escena_id)
    if (exists(clave_mtl, envir = cache_mtl, inherits = FALSE)) {
      guardado <- cache_mtl[[clave_mtl]]
      return(list(
        lineas   = guardado$lineas,
        archivos = list.files(ruta_norm, recursive = FALSE, full.names = TRUE),
        dir_int  = "."
      ))
    }

    archivos <- list.files(ruta_norm, recursive = FALSE, full.names = TRUE)
    mtls <- archivos[grepl("_MTL[.]txt$", basename(archivos), ignore.case = TRUE)]
    if (!length(mtls)) {
      detener(
        paste0("No encontr\u00e9 el archivo *_MTL.txt en la carpeta ", ruta_norm, "."),
        "Revisa que la carpeta de la escena tenga su archivo _MTL.txt original."
      )
    }

    elegido <- NULL
    for (m_f in mtls) {
      lin <- tryCatch(readLines(m_f, warn = FALSE, encoding = "UTF-8"), error = function(e) NULL)
      if (is.null(lin) || !length(lin)) {
        next
      }
      if (length(mtls) == 1L) {
        elegido <- lin
        break
      }
      val_fn <- leer_mtl_lineas(lin)
      id_m <- tryCatch(
        trimws(val_fn("PRODUCT_CONTENTS", "LANDSAT_PRODUCT_ID", obligatorio = FALSE)),
        error = function(e) NA_character_
      )
      if (identical(id_m, escena_id)) {
        elegido <- lin
        break
      }
      if (is.null(elegido)) {
        elegido <- lin
      }
    }

    if (is.null(elegido)) {
      detener(
        paste0("No se pudo leer el archivo *_MTL.txt en ", ruta_norm, "."),
        "Usa el archivo _MTL.txt original de la descarga."
      )
    }

    return(list(
      lineas   = elegido,
      archivos = archivos,
      dir_int  = "."
    ))
  }

  if (!file.exists(ruta_norm)) {
    detener(
      paste0("El archivo de la escena no existe: ", ruta_norm, "."),
      "Verifica que el archivo original no se haya movido ni borrado."
    )
  }

  es_gz <- identical(formato, "tar.gz") || es_tar_gz(ruta_norm)
  if (es_gz) {
    avisar(
      "El archivo ", basename(ruta_norm),
      " est\u00e1 en formato .tar.gz/.tgz; leer sus bandas directamente es mucho m\u00e1s lento. ",
      "Conviene descomprimirlo a .tar."
    )
  }

  info_tar <- if (exists(ruta_norm, envir = cache_tar, inherits = FALSE)) {
    cache_tar[[ruta_norm]]
  } else {
    leido <- leer_mtls_desde_tar(ruta_norm, es_gz = es_gz, incluir_archivos = TRUE)
    if (!is.null(leido)) {
      cache_tar[[ruta_norm]] <- leido
    }
    leido
  }

  if (is.null(info_tar) || !length(info_tar$mtls)) {
    detener(
      paste0("El archivo ", basename(ruta_norm), " est\u00e1 da\u00f1ado o no contiene un *_MTL.txt v\u00e1lido."),
      "Vuelve a descargar el archivo .tar completo."
    )
  }

  elegido_item <- info_tar$mtls[[1L]]
  if (length(info_tar$mtls) > 1L) {
    for (item in info_tar$mtls) {
      val_fn <- leer_mtl_lineas(item$lineas)
      id_m <- tryCatch(
        trimws(val_fn("PRODUCT_CONTENTS", "LANDSAT_PRODUCT_ID", obligatorio = FALSE)),
        error = function(e) NA_character_
      )
      if (identical(id_m, escena_id)) {
        elegido_item <- item
        break
      }
    }
  }

  list(
    lineas   = elegido_item$lineas,
    archivos = info_tar$archivos,
    dir_int  = dirname(elegido_item$ruta_interna)
  )
}

#' Abrir una escena Landsat C2 Level-2 sin cargar sus píxeles en memoria
#'
#' @noRd
abrir_una_escena_landsat <- function(fila, pol_info, cache_tar, cache_mtl) {
  ruta_norm <- normalizePath(as.character(fila$ruta[1L]), winslash = "/", mustWork = FALSE)
  escena_id <- as.character(fila$escena[1L])
  mision <- as.character(fila$mision[1L])
  grupo <- as.character(fila$grupo[1L])
  formato <- as.character(fila$formato[1L])
  fecha <- fila$fecha[1L]
  zona <- as.character(fila$zona[1L])

  fuente <- obtener_mtl_landsat(fila = fila, cache_tar = cache_tar, cache_mtl = cache_mtl)
  valor <- leer_mtl_lineas(fuente$lineas)

  nivel <- trimws(valor("PRODUCT_CONTENTS", "PROCESSING_LEVEL", obligatorio = TRUE))
  col_num <- suppressWarnings(as.integer(valor("PRODUCT_CONTENTS", "COLLECTION_NUMBER", obligatorio = TRUE)))
  if (!identical(col_num, 2L) || !(nivel %in% c("L2SP", "L2SR"))) {
    detener(
      paste0("La escena ", escena_id, " no es Landsat Collection 2 Level-2 (L2SP o L2SR)."),
      "Descarga productos Landsat Collection 2 Level-2."
    )
  }

  if ((identical(mision, "L7") || identical(grupo, "ETM")) &&
      !is.na(fecha) && fecha >= as.Date("2003-05-31")) {
    informar(
      "Escena Landsat 7 del ", format(fecha, "%Y-%m-%d"), " (", escena_id,
      "): las franjas sin dato por la falla del sensor (SLC-off, desde el 31 de mayo de 2003) ",
      "se conservan como sin dato y no se rellenan."
    )
  }

  numeros <- mapa_bandas_landsat(grupo)
  codigos <- paste0("SR_B", unname(numeros))

  mult <- vapply(numeros, function(n) {
    suppressWarnings(as.numeric(
      valor("LEVEL2_SURFACE_REFLECTANCE_PARAMETERS", paste0("REFLECTANCE_MULT_BAND_", n))
    ))
  }, numeric(1))

  suma <- vapply(numeros, function(n) {
    suppressWarnings(as.numeric(
      valor("LEVEL2_SURFACE_REFLECTANCE_PARAMETERS", paste0("REFLECTANCE_ADD_BAND_", n))
    ))
  }, numeric(1))

  if (any(!is.finite(mult)) || any(mult <= 0) || any(!is.finite(suma))) {
    detener(
      paste0("Los factores de reflectancia del MTL en ", escena_id, " no son num\u00e9ricos v\u00e1lidos."),
      "Usa el archivo _MTL.txt original de la descarga, sin editar."
    )
  }

  buscar_archivo <- function(clave, etiqueta, obligatorio = TRUE) {
    nombre_obj <- valor("PRODUCT_CONTENTS", clave, obligatorio = obligatorio)
    if (is.na(nombre_obj) || !nzchar(nombre_obj)) {
      return(NA_character_)
    }
    obj_up <- toupper(trimws(nombre_obj))

    if (identical(formato, "carpeta")) {
      coinc <- fuente$archivos[toupper(basename(fuente$archivos)) == obj_up]
      if (length(coinc) != 1L) {
        if (!obligatorio) {
          return(NA_character_)
        }
        detener(
          paste0("Falta ", etiqueta, " (", nombre_obj, ") en la carpeta descomprimida ", ruta_norm, "."),
          "Usa el archivo .tar original completo y borra o mueve la carpeta descomprimida incompleta."
        )
      }
      return(normalizePath(coinc[1L], winslash = "/", mustWork = TRUE))
    }

    cand <- fuente$archivos[toupper(basename(fuente$archivos)) == obj_up]
    if (length(cand) > 1L && !identical(fuente$dir_int, ".")) {
      cand2 <- cand[dirname(cand) == fuente$dir_int]
      if (length(cand2) == 1L) {
        cand <- cand2
      }
    }
    if (length(cand) != 1L) {
      if (!obligatorio) {
        return(NA_character_)
      }
      detener(
        paste0("Falta ", etiqueta, " (", nombre_obj, ") dentro de ", basename(ruta_norm), "."),
        "Usa el archivo .tar original completo de la descarga."
      )
    }
    sprintf("/vsitar/{%s}/%s", ruta_norm, cand[1L])
  }

  rutas_refl <- vapply(seq_along(numeros), function(i) {
    n <- numeros[[i]]
    buscar_archivo(
      paste0("FILE_NAME_BAND_", n),
      paste0("la banda SR_B", n, " (", names(numeros)[i], ")")
    )
  }, character(1))
  names(rutas_refl) <- names(numeros)

  ruta_qa <- buscar_archivo("FILE_NAME_QUALITY_L1_PIXEL", "la capa de calidad QA_PIXEL")
  ruta_radsat <- buscar_archivo(
    "FILE_NAME_QUALITY_L1_RADIOMETRIC_SATURATION",
    "la capa de saturaci\u00f3n QA_RADSAT"
  )

  ruta_aerosol <- if (identical(grupo, "OLI")) {
    buscar_archivo("FILE_NAME_QUALITY_L2_AEROSOL", "la capa de aerosol SR_QA_AEROSOL")
  } else {
    buscar_archivo(
      "FILE_NAME_ATMOSPHERIC_OPACITY",
      "la capa de opacidad atmosf\u00e9rica SR_ATMOS_OPACITY",
      obligatorio = FALSE
    )
  }

  bandas_refl <- lapply(seq_along(rutas_refl), function(i) {
    abrir_raster_virtual(rutas_refl[[i]], paste0("la banda ", codigos[i]))
  })
  names(bandas_refl) <- names(rutas_refl)

  r_calidad <- abrir_raster_virtual(ruta_qa, "QA_PIXEL")
  r_saturacion <- abrir_raster_virtual(ruta_radsat, "QA_RADSAT")

  r_aerosol <- NULL
  if (identical(grupo, "OLI")) {
    r_aerosol <- abrir_raster_virtual(ruta_aerosol, "SR_QA_AEROSOL")
  } else if (!is.na(ruta_aerosol)) {
    r_aerosol <- abrir_raster_virtual(ruta_aerosol, "SR_ATMOS_OPACITY")
  } else {
    avisar(
      "La escena ", escena_id,
      " no incluye la capa de opacidad atmosf\u00e9rica (SR_ATMOS_OPACITY); 'aerosol' queda como NULL."
    )
  }

  ref_30 <- bandas_refl[[1L]]
  for (i in seq_along(bandas_refl)) {
    validar_banda_original(bandas_refl[[i]], ref_30, 30, paste0("La banda ", codigos[i]))
  }
  validar_banda_original(r_calidad, ref_30, 30, "La capa QA_PIXEL")
  validar_banda_original(r_saturacion, ref_30, 30, "La capa QA_RADSAT")
  if (!is.null(r_aerosol)) {
    etq_aer <- if (identical(grupo, "OLI")) "La capa SR_QA_AEROSOL" else "La capa SR_ATMOS_OPACITY"
    validar_banda_original(r_aerosol, ref_30, 30, etq_aer)
  }

  ext_30 <- NULL
  pol_escena <- NULL
  area_pol_ha <- NA_real_

  if (!is.null(pol_info$vect)) {
    prep <- preparar_poligono_escena(
      pol_entrada = pol_info$vect,
      plantillas  = list("30" = terra::rast(ref_30)),
      escena_id   = escena_id
    )
    ext_30 <- prep$extensiones[["30"]]
    pol_escena <- prep$poligono
    area_pol_ha <- prep$area_total_ha
  }

  for (i in seq_along(bandas_refl)) {
    terra::NAflag(bandas_refl[[i]]) <- suma[[i]]
    terra::scoff(bandas_refl[[i]]) <- cbind(mult[[i]], suma[[i]])
    if (!is.null(ext_30)) {
      terra::window(bandas_refl[[i]]) <- ext_30
    }
  }

  r30 <- do.call(c, unname(bandas_refl))
  names(r30) <- names(numeros)

  if (!is.null(ext_30)) {
    terra::window(r_calidad) <- ext_30
    terra::window(r_saturacion) <- ext_30
  }

  if (!is.null(r_aerosol)) {
    if (identical(grupo, "OLI")) {
      if (!is.null(ext_30)) {
        terra::window(r_aerosol) <- ext_30
      }
    } else {
      terra::NAflag(r_aerosol) <- -9999 * 0.001
      terra::scoff(r_aerosol) <- cbind(0.001, 0)
      if (!is.null(ext_30)) {
        terra::window(r_aerosol) <- ext_30
      }
    }
  }

  tabla_bandas <- data.frame(
    resolucion = rep(30L, length(numeros)),
    nombre     = names(numeros),
    codigo     = codigos,
    escala     = as.numeric(mult),
    suma       = as.numeric(suma),
    ruta       = unname(as.character(rutas_refl)),
    stringsAsFactors = FALSE
  )

  meta <- list(
    escena           = escena_id,
    satelite         = "Landsat",
    mision           = mision,
    grupo            = grupo,
    fecha            = fecha,
    zona             = zona,
    formato          = formato,
    ruta             = ruta_norm,
    nivel            = nivel,
    linea_base       = NA_character_,
    longitudes       = longitudes_landsat(grupo),
    area_poligono_ha = area_pol_ha,
    sufijo           = pol_info$sufijo,
    bandas           = tabla_bandas
  )

  structure(
    list(
      refl       = list(r30 = r30),
      calidad    = r_calidad,
      saturacion = r_saturacion,
      aerosol    = r_aerosol,
      poligono   = pol_escena,
      meta       = meta
    ),
    class = "escena"
  )
}

#' Obtener el XML y el listado de imágenes del único gránulo Sentinel-2
#'
#' @noRd
obtener_fuente_s2 <- function(fila, cache_zip) {
  ruta_norm <- normalizePath(as.character(fila$ruta[1L]), winslash = "/", mustWork = FALSE)
  escena_id <- as.character(fila$escena[1L])
  formato <- as.character(fila$formato[1L])

  if (identical(formato, "carpeta")) {
    if (!dir.exists(ruta_norm)) {
      detener(
        paste0("La carpeta de la escena Sentinel-2 no existe: ", ruta_norm, "."),
        "Verifica que la carpeta .SAFE original no se haya movido ni borrado."
      )
    }
    ruta_xml <- file.path(ruta_norm, "MTD_MSIL2A.xml")
    if (!file.exists(ruta_xml)) {
      archivos_raiz <- list.files(ruta_norm, recursive = FALSE, full.names = TRUE)
      coinc_xml <- archivos_raiz[grepl("^MTD_MSIL2A[.]xml$", basename(archivos_raiz), ignore.case = TRUE)]
      if (length(coinc_xml) != 1L) {
        detener(
          paste0("No encontr\u00e9 MTD_MSIL2A.xml en la carpeta ", ruta_norm, "."),
          "Usa la carpeta .SAFE completa o el archivo .zip original."
        )
      }
      ruta_xml <- coinc_xml[1L]
    }

    lineas_xml <- tryCatch(
      readLines(ruta_xml, warn = FALSE, encoding = "UTF-8"),
      error = function(e) NULL
    )
    if (is.null(lineas_xml) || !length(lineas_xml)) {
      detener(
        paste0("No se pudo leer MTD_MSIL2A.xml en ", ruta_norm, "."),
        "Usa el archivo MTD_MSIL2A.xml original del producto."
      )
    }

    dir_granule <- file.path(ruta_norm, "GRANULE")
    granulos <- if (dir.exists(dir_granule)) {
      list.dirs(dir_granule, recursive = FALSE, full.names = TRUE)
    } else {
      character(0)
    }
    if (length(granulos) != 1L) {
      detener(
        paste0(
          "Debe haber una sola carpeta dentro de GRANULE en ", basename(ruta_norm),
          " (encontr\u00e9 ", length(granulos), ")."
        ),
        "Usa una carpeta .SAFE completa sin mezclar gr\u00e1nulos, o usa el .zip original."
      )
    }

    imagenes <- list.files(
      granulos[1L],
      recursive   = TRUE,
      full.names  = TRUE,
      pattern     = "[.](jp2|tif|tiff)$",
      ignore.case = TRUE
    )
    imagenes <- normalizePath(imagenes, winslash = "/", mustWork = TRUE)

    return(list(
      xml_texto      = paste(lineas_xml, collapse = "\n"),
      imagenes       = imagenes,
      formatear_ruta = function(x) x
    ))
  }

  if (!file.exists(ruta_norm)) {
    detener(
      paste0("El archivo .zip de la escena no existe: ", ruta_norm, "."),
      "Verifica que el archivo .zip original no se haya movido ni borrado."
    )
  }

  info_z <- if (exists(ruta_norm, envir = cache_zip, inherits = FALSE)) {
    cache_zip[[ruta_norm]]
  } else {
    leido <- leer_info_zip_s2(ruta_norm)
    if (!is.null(leido)) {
      cache_zip[[ruta_norm]] <- leido
    }
    leido
  }

  if (is.null(info_z) || !length(info_z$xmls)) {
    detener(
      paste0("El archivo ", basename(ruta_norm), " est\u00e1 da\u00f1ado o no contiene MTD_MSIL2A.xml."),
      "Usa el archivo .zip original completo de Sentinel-2 Level-2A."
    )
  }

  elegido_xml <- info_z$xmls[[1L]]
  if (length(info_z$xmls) > 1L) {
    for (x_item in info_z$xmls) {
      uri <- xml_valor(x_item$texto, "PRODUCT_URI")
      if (is.na(uri)) {
        uri <- xml_valor(x_item$texto, "PRODUCT_URI_2A")
      }
      prod <- if (!is.na(uri)) sub("[.](SAFE|zip|ZIP)$", "", trimws(uri)) else ""
      if (identical(prod, escena_id)) {
        elegido_xml <- x_item
        break
      }
    }
  }

  pref_xml <- dirname(elegido_xml$ruta_interna)
  pref_gran <- if (identical(pref_xml, ".")) "GRANULE/" else paste0(pref_xml, "/GRANULE/")
  en_gran <- info_z$internos[startsWith(info_z$internos, pref_gran)]
  pref_esc <- gsub("([.|()\\^{}+$*?]|\\[|\\])", "\\\\\\1", pref_gran)
  sub_g <- sub(paste0("^", pref_esc), "", en_gran)
  nombres_g <- unique(sub("/.*$", "", sub_g[nzchar(sub_g)]))
  nombres_g <- nombres_g[nzchar(nombres_g)]

  if (length(nombres_g) != 1L) {
    detener(
      paste0(
        "Debe haber una sola carpeta dentro de GRANULE en ", basename(ruta_norm),
        " (encontr\u00e9 ", length(nombres_g), ")."
      ),
      "Usa el archivo .zip original completo de Sentinel-2 Level-2A."
    )
  }

  pref_unico <- paste0(pref_gran, nombres_g[1L], "/")
  en_unico <- en_gran[startsWith(en_gran, pref_unico)]
  imagenes <- en_unico[grepl("[.](jp2|tif|tiff)$", en_unico, ignore.case = TRUE)]

  list(
    xml_texto      = elegido_xml$texto,
    imagenes       = imagenes,
    formatear_ruta = function(x) sprintf("/vsizip/{%s}/%s", ruta_norm, x)
  )
}

#' Abrir una escena Sentinel-2 Level-2A sin cargar sus píxeles en memoria
#'
#' @noRd
abrir_una_escena_s2 <- function(fila, pol_info, cache_zip) {
  ruta_norm <- normalizePath(as.character(fila$ruta[1L]), winslash = "/", mustWork = FALSE)
  escena_id <- as.character(fila$escena[1L])
  mision <- as.character(fila$mision[1L])
  formato <- as.character(fila$formato[1L])
  fecha <- fila$fecha[1L]
  zona <- as.character(fila$zona[1L])

  fuente <- obtener_fuente_s2(fila = fila, cache_zip = cache_zip)
  rad <- leer_radiometria_xml_s2(
    xml            = fuente$xml_texto,
    nombre_visible = basename(ruta_norm)
  )

  if (isTRUE(rad$informar_sin_offset)) {
    informar(
      "Escena Sentinel-2 ", escena_id, " (l\u00ednea base ", rad$linea_base,
      ", anterior a 04.00): sin BOA_ADD_OFFSET en el XML; se usa desplazamiento 0."
    )
  }

  cod_10 <- c(azul = "B02", verde = "B03", rojo = "B04", nir = "B08")
  cod_20 <- c(
    azul = "B02", verde = "B03", rojo = "B04",
    borde_rojo = "B05", nir_estrecho = "B8A", swir1 = "B11", swir2 = "B12"
  )

  cat_ids <- catalogo_band_id_s2()
  cods_unicos <- unique(c(unname(cod_10), unname(cod_20)))
  offsets_cod <- stats::setNames(rad$offsets[cat_ids[cods_unicos]], cods_unicos)
  if (anyNA(offsets_cod) || any(!is.finite(offsets_cod))) {
    faltantes <- cods_unicos[is.na(offsets_cod) | !is.finite(offsets_cod)]
    detener(
      paste0(
        "Falta BOA_ADD_OFFSET en MTD_MSIL2A.xml para las bandas: ",
        paste(faltantes, collapse = ", "), "."
      ),
      "Usa el archivo MTD_MSIL2A.xml original del producto, sin editar."
    )
  }

  buscar_imagen <- function(codigo, res_m, obligatorio = TRUE) {
    patron <- paste0("(^|_)", codigo, "_", res_m, "m[.](jp2|tif|tiff)$")
    coinc <- fuente$imagenes[grepl(patron, basename(fuente$imagenes), ignore.case = TRUE)]

    if (length(coinc) == 0L) {
      if (!obligatorio) {
        return(NA_character_)
      }
      if (identical(formato, "carpeta")) {
        detener(
          paste0("Falta la banda ", codigo, " de ", res_m, " m en la carpeta descomprimida ", ruta_norm, "."),
          "Usa el archivo .zip original completo y borra o mueve la carpeta .SAFE incompleta."
        )
      }
      detener(
        paste0("Falta la banda ", codigo, " de ", res_m, " m dentro de ", basename(ruta_norm), "."),
        "Usa el archivo .zip original completo de Sentinel-2 Level-2A."
      )
    }

    if (length(coinc) > 1L) {
      if (!obligatorio) {
        return(NA_character_)
      }
      detener(
        paste0("La banda ", codigo, " de ", res_m, " m aparece repetida en ", basename(ruta_norm), "."),
        "Usa el producto Sentinel-2 Level-2A original sin duplicar archivos dentro de GRANULE."
      )
    }

    fuente$formatear_ruta(coinc[1L])
  }

  rutas_10 <- vapply(cod_10, buscar_imagen, character(1), res_m = 10L, obligatorio = TRUE)
  rutas_20 <- vapply(cod_20, buscar_imagen, character(1), res_m = 20L, obligatorio = TRUE)
  ruta_scl <- buscar_imagen("SCL", 20L, obligatorio = TRUE)
  ruta_aot <- buscar_imagen("AOT", 20L, obligatorio = FALSE)

  bandas_10 <- lapply(seq_along(rutas_10), function(i) {
    abrir_raster_virtual(rutas_10[[i]], paste0("la banda ", cod_10[[i]], " de 10 m"))
  })
  names(bandas_10) <- names(cod_10)

  bandas_20 <- lapply(seq_along(rutas_20), function(i) {
    abrir_raster_virtual(rutas_20[[i]], paste0("la banda ", cod_20[[i]], " de 20 m"))
  })
  names(bandas_20) <- names(cod_20)

  r_scl <- abrir_raster_virtual(ruta_scl, "la capa SCL de 20 m")

  r_aot <- NULL
  if (!is.na(ruta_aot) && is.finite(rad$q_aot) && rad$q_aot > 0) {
    r_aot <- abrir_raster_virtual(ruta_aot, "la capa AOT de 20 m")
  } else {
    avisar(
      "La escena ", escena_id,
      " no incluye la capa AOT de 20 m o AOT_QUANTIFICATION_VALUE en el XML; 'aerosol' queda como NULL."
    )
  }

  ref_10 <- bandas_10[[1L]]
  for (i in seq_along(bandas_10)) {
    validar_banda_original(
      bandas_10[[i]],
      ref_10,
      10,
      paste0("La banda ", cod_10[[i]], " de 10 m")
    )
  }

  ref_20 <- bandas_20[[1L]]
  for (i in seq_along(bandas_20)) {
    validar_banda_original(
      bandas_20[[i]],
      ref_20,
      20,
      paste0("La banda ", cod_20[[i]], " de 20 m")
    )
  }
  validar_banda_original(r_scl, ref_20, 20, "La capa SCL de 20 m")
  if (!is.null(r_aot)) {
    validar_banda_original(r_aot, ref_20, 20, "La capa AOT de 20 m")
  }

  if (!terra::same.crs(ref_10, r_scl) ||
      any(abs(c(terra::xmin(ref_10), terra::ymax(ref_10)) - c(terra::xmin(r_scl), terra::ymax(r_scl))) > 1e-6) ||
      terra::nrow(ref_10) != 2L * terra::nrow(r_scl) ||
      terra::ncol(ref_10) != 2L * terra::ncol(r_scl)) {
    detener(
      paste0("Las bandas de 10 m y 20 m de ", escena_id, " no comparten esquina o proporci\u00f3n 2:1."),
      "Usa las bandas originales sin recortar del mismo producto Sentinel-2."
    )
  }

  ext_10 <- NULL
  ext_20 <- NULL
  pol_escena <- NULL
  area_pol_ha <- NA_real_

  if (!is.null(pol_info$vect)) {
    prep <- preparar_poligono_escena(
      pol_entrada = pol_info$vect,
      plantillas  = list(
        "10" = terra::rast(ref_10),
        "20" = terra::rast(ref_20)
      ),
      escena_id   = escena_id
    )
    ext_10 <- prep$extensiones[["10"]]
    ext_20 <- prep$extensiones[["20"]]
    pol_escena <- prep$poligono
    area_pol_ha <- prep$area_total_ha
  }

  escala_q <- 1 / rad$q
  sumas_10 <- as.numeric(offsets_cod[unname(cod_10)]) / rad$q
  sumas_20 <- as.numeric(offsets_cod[unname(cod_20)]) / rad$q

  for (i in seq_along(bandas_10)) {
    terra::NAflag(bandas_10[[i]]) <- sumas_10[[i]]
    terra::scoff(bandas_10[[i]]) <- cbind(escala_q, sumas_10[[i]])
    if (!is.null(ext_10)) {
      terra::window(bandas_10[[i]]) <- ext_10
    }
  }
  for (i in seq_along(bandas_20)) {
    terra::NAflag(bandas_20[[i]]) <- sumas_20[[i]]
    terra::scoff(bandas_20[[i]]) <- cbind(escala_q, sumas_20[[i]])
    if (!is.null(ext_20)) {
      terra::window(bandas_20[[i]]) <- ext_20
    }
  }

  r10 <- do.call(c, unname(bandas_10))
  names(r10) <- names(cod_10)

  r20 <- do.call(c, unname(bandas_20))
  names(r20) <- names(cod_20)

  if (!is.null(ext_20)) {
    terra::window(r_scl) <- ext_20
  }

  if (!is.null(r_aot)) {
    terra::NAflag(r_aot) <- 0
    terra::scoff(r_aot) <- cbind(1 / rad$q_aot, 0)
    if (!is.null(ext_20)) {
      terra::window(r_aot) <- ext_20
    }
  }

  tabla_bandas <- data.frame(
    resolucion = c(rep(10L, length(cod_10)), rep(20L, length(cod_20))),
    nombre     = c(names(cod_10), names(cod_20)),
    codigo     = c(unname(cod_10), unname(cod_20)),
    escala     = rep(escala_q, length(cod_10) + length(cod_20)),
    suma       = c(sumas_10, sumas_20),
    ruta       = c(unname(as.character(rutas_10)), unname(as.character(rutas_20))),
    stringsAsFactors = FALSE
  )

  meta <- list(
    escena           = escena_id,
    satelite         = "Sentinel-2",
    mision           = mision,
    grupo            = "S2",
    fecha            = fecha,
    zona             = zona,
    formato          = formato,
    ruta             = ruta_norm,
    nivel            = rad$nivel,
    linea_base       = if (is.na(rad$linea_base)) NA_character_ else as.character(rad$linea_base),
    longitudes       = rad$longitudes,
    area_poligono_ha = area_pol_ha,
    sufijo           = pol_info$sufijo,
    bandas           = tabla_bandas
  )

  structure(
    list(
      refl       = list(r10 = r10, r20 = r20),
      calidad    = r_scl,
      saturacion = NULL,
      aerosol    = r_aot,
      poligono   = pol_escena,
      meta       = meta
    ),
    class = "escena"
  )
}

#' Nombre de la carpeta y prefijo de los archivos de resultados de una escena
#'
#' @param meta Lista `meta` de una escena.
#' @param sufijo `""`, `"_nombre"` o `"_recorte"`.
#' @return Lista con `subcarpeta` (`<AAAAMMDD>_<mision>_<zona><sufijo>`) y
#'   `prefijo` (`<AAAAMMDD>_<mision>`).
#' @noRd
nombres_salida_escena <- function(meta, sufijo) {
  fecha_txt <- format(meta$fecha, "%Y%m%d")
  zona <- meta$zona
  zona_txt <- if (is.null(zona) || is.na(zona) || !nzchar(zona)) "SINZONA" else zona
  list(
    subcarpeta = paste0(fecha_txt, "_", meta$mision, "_", zona_txt, sufijo),
    prefijo    = paste0(fecha_txt, "_", meta$mision)
  )
}

#' Detener si una ruta de salida supera el límite de 240 caracteres
#'
#' @param rutas Vector de rutas.
#' @return `NULL` invisible.
#' @noRd
validar_largo_rutas <- function(rutas) {
  exceden <- rutas[nchar(rutas) > 240L]
  if (length(exceden) > 0L) {
    detener(
      paste0(
        "La ruta de salida supera el l\u00edmite de 240 caracteres (",
        nchar(exceden[1L]), " caracteres): ", exceden[1L], "."
      ),
      "Indica una 'carpeta_salida' m\u00e1s corta, por ejemplo \"C:/resultados\"."
    )
  }
  invisible(NULL)
}

#' Crear la carpeta de salida si no existe
#'
#' @param dir_destino Ruta de la carpeta.
#' @return `NULL` invisible.
#' @noRd
crear_carpeta_salida <- function(dir_destino) {
  if (!dir.exists(dir_destino)) {
    ok_dir <- dir.create(dir_destino, recursive = TRUE, showWarnings = FALSE)
    if (!ok_dir && !dir.exists(dir_destino)) {
      detener(
        paste0("No se pudo crear la carpeta de salida: ", dir_destino, "."),
        "Verifica que tengas permisos de escritura en esa ubicaci\u00f3n."
      )
    }
  }
  invisible(NULL)
}

#' Escribir la máscara de un polígono (1 dentro, 0 fuera) en un archivo temporal
#'
#' @param poligono `SpatVector` en el sistema de la escena.
#' @param r_ref `SpatRaster` que define la geometría.
#' @param archivo Ruta del GeoTIFF temporal; quien llama lo borra.
#' @return `SpatRaster` de una capa.
#' @noRd
escribir_mascara_poligono <- function(poligono, r_ref, archivo) {
  terra::rasterize(
    poligono,
    terra::rast(r_ref, nlyrs = 1L),
    field      = 1L,
    background = 0L,
    touches    = FALSE,
    filename   = archivo,
    overwrite  = TRUE,
    wopt       = list(datatype = "INT1U", progress = 0)
  )
}

#' Guardar en disco la reflectancia y las capas de calidad de una escena abierta
#'
#' @param esc Objeto de clase `"escena"`.
#' @param sufijo_pol Sufijo de carpeta correspondiente al polígono (`""`, `"_nombre"` o `"_recorte"`).
#' @param carpeta_salida `NULL` o ruta de carpeta base indicada por el usuario.
#' @return `NULL` invisible.
#' @noRd
guardar_escena_disco <- function(esc, sufijo_pol, carpeta_salida) {
  m <- esc$meta
  base_salida <- if (is.null(carpeta_salida)) {
    dirname(m$ruta)
  } else {
    normalizePath(trimws(carpeta_salida), winslash = "/", mustWork = FALSE)
  }

  nombres <- nombres_salida_escena(m, sufijo_pol)
  dir_destino <- file.path(base_salida, "RES_REFLECTANCIA", nombres$subcarpeta, fsep = "/")
  pref <- nombres$prefijo

  tareas <- if (identical(m$grupo, "S2")) {
    list(
      list(
        nombre_archivo = paste0(pref, "_REFL_10m.tif"),
        raster         = esc$refl$r10,
        nombres_capas  = names(esc$refl$r10),
        datatype       = "FLT4S",
        naflag         = -9999,
        valor_fuera    = NA_real_,
        es_float       = TRUE,
        res_key        = "10"
      ),
      list(
        nombre_archivo = paste0(pref, "_REFL_20m.tif"),
        raster         = esc$refl$r20,
        nombres_capas  = names(esc$refl$r20),
        datatype       = "FLT4S",
        naflag         = -9999,
        valor_fuera    = NA_real_,
        es_float       = TRUE,
        res_key        = "20"
      ),
      list(
        nombre_archivo = paste0(pref, "_SCL_20m.tif"),
        raster         = esc$calidad,
        nombres_capas  = "SCL",
        datatype       = "INT1U",
        naflag         = NULL,
        valor_fuera    = 0,
        es_float       = FALSE,
        res_key        = "20"
      )
    )
  } else {
    list(
      list(
        nombre_archivo = paste0(pref, "_REFL_30m.tif"),
        raster         = esc$refl$r30,
        nombres_capas  = names(esc$refl$r30),
        datatype       = "FLT4S",
        naflag         = -9999,
        valor_fuera    = NA_real_,
        es_float       = TRUE,
        res_key        = "30"
      ),
      list(
        nombre_archivo = paste0(pref, "_QA_PIXEL_30m.tif"),
        raster         = esc$calidad,
        nombres_capas  = "QA_PIXEL",
        datatype       = "INT2U",
        naflag         = NULL,
        valor_fuera    = 1,
        es_float       = FALSE,
        res_key        = "30"
      ),
      list(
        nombre_archivo = paste0(pref, "_QA_RADSAT_30m.tif"),
        raster         = esc$saturacion,
        nombres_capas  = "QA_RADSAT",
        datatype       = "INT2U",
        naflag         = NULL,
        valor_fuera    = 0,
        es_float       = FALSE,
        res_key        = "30"
      )
    )
  }

  rutas_finales <- vapply(
    tareas,
    function(t) file.path(dir_destino, t$nombre_archivo, fsep = "/"),
    character(1)
  )
  validar_largo_rutas(rutas_finales)

  existen <- file.exists(rutas_finales)
  for (idx_ex in which(existen)) {
    avisar(
      "El archivo ya existe y no se sobrescribi\u00f3: ", rutas_finales[idx_ex],
      ". Elige otra 'carpeta_salida' o borra el archivo si deseas generarlo de nuevo."
    )
  }

  pendientes <- which(!existen)
  if (!length(pendientes)) {
    informar("Carpeta de salida revisada (sin archivos nuevos por escribir): ", dir_destino)
    return(invisible(NULL))
  }

  crear_carpeta_salida(dir_destino)

  mascaras_pol <- list()
  archivos_masc_tmp <- character(0)
  on.exit({
    if (length(archivos_masc_tmp)) {
      unlink(archivos_masc_tmp, force = TRUE)
    }
  }, add = TRUE)

  if (!is.null(esc$poligono)) {
    res_necesarias <- unique(vapply(tareas[pendientes], `[[`, character(1), "res_key"))
    for (rk in res_necesarias) {
      idx_t <- pendientes[vapply(tareas[pendientes], `[[`, character(1), "res_key") == rk][1L]
      f_masc <- tempfile(pattern = paste0("masc_", rk, "m_"), fileext = ".tif")
      archivos_masc_tmp <- c(archivos_masc_tmp, f_masc)
      mascaras_pol[[rk]] <- escribir_mascara_poligono(
        esc$poligono, tareas[[idx_t]]$raster, f_masc
      )
    }
  }

  for (idx in pendientes) {
    t_item <- tareas[[idx]]
    masc <- if (!is.null(esc$poligono)) mascaras_pol[[t_item$res_key]] else NULL
    escribir_geotiff_por_bloques(
      r_origen       = t_item$raster,
      ruta_final     = rutas_finales[idx],
      nombre_archivo = t_item$nombre_archivo,
      nombres_capas  = t_item$nombres_capas,
      datatype       = t_item$datatype,
      naflag         = t_item$naflag,
      es_float       = t_item$es_float,
      mascara_pol    = masc,
      valor_fuera    = t_item$valor_fuera
    )
  }

  informar("Archivos guardados en: ", dir_destino)
  invisible(NULL)
}

#' Escribir un GeoTIFF por bloques de hasta 256 filas usando un archivo provisional
#'
#' @param r_origen `SpatRaster` que se lee.
#' @param ruta_final Ruta del GeoTIFF definitivo.
#' @param nombre_archivo Texto que se muestra en los mensajes de avance.
#' @param nombres_capas Nombres de las capas que se escriben. Pueden ser menos
#'   que las de `r_origen` si `por_bloque` las combina.
#' @param mascara_pol Máscara del polígono (1 dentro) o `NULL`.
#' @param valor_fuera Valor que se escribe fuera del polígono.
#' @param opciones_extra Opciones de creación de GDAL adicionales.
#' @param por_bloque `NULL` o función que recibe la matriz del bloque, ya con el
#'   polígono aplicado, y devuelve la matriz que se escribe.
#' @param antes_de_finalizar `NULL` o función sin argumentos que se ejecuta
#'   cuando el archivo está completo y antes de darle su nombre final. Si se
#'   detiene, no queda ningún archivo nuevo y el anterior sigue intacto.
#' @param avance Función que recibe el porcentaje y muestra el mensaje.
#' @param sobrescribir `TRUE` reemplaza `ruta_final` si ya existe.
#' @param filas_bloque Máximo de filas por bloque.
#' @return `TRUE` si se escribió `ruta_final`; `FALSE` si ya existía. Invisible.
#' @noRd
escribir_geotiff_por_bloques <- function(r_origen, ruta_final, nombre_archivo,
                                         nombres_capas, datatype, naflag = NULL,
                                         es_float, mascara_pol = NULL,
                                         valor_fuera = NA_real_,
                                         opciones_extra = NULL,
                                         por_bloque = NULL,
                                         antes_de_finalizar = NULL,
                                         avance = NULL,
                                         sobrescribir = FALSE,
                                         filas_bloque = 256L) {
  if (is.null(avance)) {
    avance <- function(pct) informar("Guardando ", nombre_archivo, ": ", pct, " %")
  }
  dir_salida <- dirname(ruta_final)
  ruta_prov <- gsub(
    "\\\\",
    "/",
    tempfile(pattern = ".p_", tmpdir = dir_salida, fileext = ".tif")
  )

  if (nchar(ruta_prov) > 240L) {
    detener(
      paste0("La ruta provisional supera el l\u00edmite de 240 caracteres: ", ruta_prov, "."),
      "Indica una 'carpeta_salida' m\u00e1s corta."
    )
  }

  r_salida <- terra::rast(r_origen, nlyrs = length(nombres_capas))
  names(r_salida) <- nombres_capas

  lectura_abierta <- FALSE
  masc_abierta <- FALSE
  escritura_abierta <- FALSE

  on.exit({
    if (escritura_abierta) {
      try(terra::writeStop(r_salida), silent = TRUE)
    }
    if (masc_abierta && !is.null(mascara_pol)) {
      try(terra::readStop(mascara_pol), silent = TRUE)
    }
    if (lectura_abierta) {
      try(terra::readStop(r_origen), silent = TRUE)
    }
    if (file.exists(ruta_prov)) {
      unlink(ruta_prov, force = TRUE)
    }
  }, add = TRUE)

  opciones_gdal <- c(
    "COMPRESS=DEFLATE",
    "TILED=YES",
    "BIGTIFF=IF_SAFER",
    if (isTRUE(es_float)) "PREDICTOR=3",
    opciones_extra
  )

  wopt <- if (is.null(naflag)) {
    list(
      datatype = datatype,
      gdal     = opciones_gdal,
      progress = 0
    )
  } else {
    list(
      datatype = datatype,
      NAflag   = naflag,
      gdal     = opciones_gdal,
      progress = 0
    )
  }

  terra::readStart(r_origen)
  lectura_abierta <- TRUE

  if (!is.null(mascara_pol)) {
    terra::readStart(mascara_pol)
    masc_abierta <- TRUE
  }

  terra::writeStart(r_salida, filename = ruta_prov, overwrite = TRUE, wopt = wopt)
  escritura_abierta <- TRUE

  total_filas <- terra::nrow(r_origen)
  inicios <- seq.int(1L, total_filas, by = filas_bloque)
  n_filas_bl <- pmin(filas_bloque, total_filas - inicios + 1L)
  ultimo_decil <- 0L

  for (b in seq_along(inicios)) {
    f0 <- inicios[b]
    nf <- n_filas_bl[b]
    vals <- terra::readValues(r_origen, row = f0, nrows = nf, mat = TRUE)

    if (!is.null(mascara_pol)) {
      dentro <- terra::readValues(mascara_pol, row = f0, nrows = nf, mat = FALSE) == 1
      fuera <- is.na(dentro) | !dentro
      if (any(fuera)) {
        vals[fuera, ] <- valor_fuera
      }
    }

    if (!is.null(por_bloque)) {
      vals <- por_bloque(vals)
    }

    terra::writeValues(r_salida, vals, start = f0, nrows = nf)

    fila_fin <- f0 + nf - 1L
    decil <- as.integer(floor(100 * fila_fin / total_filas)) %/% 10L
    if (decil > ultimo_decil) {
      ultimo_decil <- decil
      avance(decil * 10L)
    }
  }

  terra::writeStop(r_salida)
  escritura_abierta <- FALSE

  if (masc_abierta && !is.null(mascara_pol)) {
    terra::readStop(mascara_pol)
    masc_abierta <- FALSE
  }
  terra::readStop(r_origen)
  lectura_abierta <- FALSE

  if (!is.null(antes_de_finalizar)) {
    antes_de_finalizar()
  }

  finalizar_archivo_provisional(ruta_prov, ruta_final, sobrescribir)
}

#' Dar su nombre definitivo a un archivo provisional ya completo
#'
#' Si `ruta_final` existe y no se puede reemplazar (en Windows, porque está
#' abierto en otro programa), se detiene sin tocarlo.
#'
#' @return `TRUE` si quedó `ruta_final`; `FALSE` si ya existía y no se debía
#'   sobrescribir. Invisible.
#' @noRd
finalizar_archivo_provisional <- function(ruta_prov, ruta_final, sobrescribir = FALSE) {
  if (file.exists(ruta_final) && !isTRUE(sobrescribir)) {
    unlink(ruta_prov, force = TRUE)
    avisar(
      "El archivo ya existe y no se sobrescribi\u00f3: ", ruta_final,
      ". Elige otra 'carpeta_salida' o borra el archivo si deseas generarlo de nuevo."
    )
    return(invisible(FALSE))
  }

  renombrado <- suppressWarnings(file.rename(ruta_prov, ruta_final))
  if (!isTRUE(renombrado) && file.exists(ruta_final)) {
    unlink(ruta_prov, force = TRUE)
    detener(
      paste0("No se pudo reemplazar el archivo porque est\u00e1 abierto o protegido: ", ruta_final, "."),
      "Ci\u00e9rralo en QGIS, o reinicia R si viene de un resultado anterior, y vuelve a intentarlo. El archivo anterior no cambi\u00f3."
    )
  }
  if (!isTRUE(renombrado)) {
    copiado <- suppressWarnings(file.copy(ruta_prov, ruta_final, overwrite = FALSE))
    if (!isTRUE(copiado)) {
      detener(
        paste0("No se pudo guardar el archivo final: ", ruta_final, "."),
        "Verifica permisos de escritura y espacio disponible en el disco."
      )
    }
    unlink(ruta_prov, force = TRUE)
  }

  invisible(TRUE)
}
