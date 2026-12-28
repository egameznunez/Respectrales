#' Buscar escenas Landsat y Sentinel-2 en una carpeta
#'
#' Revisa una carpeta en busca de imágenes Landsat 4, 5, 7, 8 y 9 (Collection 2,
#' Level-2: L2SP y L2SR) y Sentinel-2 Level-2A, y devuelve una tabla numerada,
#' ordenada por fecha y nombre de escena. Únicamente se leen los archivos de
#' metadatos (`*_MTL.txt` y `MTD_MSIL2A.xml`), por lo que no se abren las bandas
#' ni se descomprimen las imágenes completas.
#'
#' Si la misma escena aparece en más de un formato, se conserva la de mayor
#' prioridad: carpeta descomprimida, luego `.tar` o `.zip`, y por último
#' `.tar.gz` o `.tgz`. Las carpetas de resultados cuyo nombre empieza con `RES_`
#' se ignoran.
#'
#' El número de escena (`n`) se asigna antes de filtrar por `sensor`,
#' `fecha_inicio` o `fecha_fin`. Así, cada escena mantiene el mismo número aunque
#' la tabla esté filtrada.
#'
#' @param carpeta Ruta a una carpeta existente que contiene las escenas, o que es
#'   ella misma una escena descomprimida. Por defecto es `getwd()`, la carpeta de
#'   trabajo actual de R.
#' @param sensor Sensor que se incluye en la tabla: `"todos"` (por defecto),
#'   `"landsat"` o `"sentinel2"`, sin distinguir mayúsculas ni minúsculas.
#' @param fecha_inicio Fecha inicial del filtro (incluida). Acepta `NULL` (por
#'   defecto, sin límite inicial), un objeto `Date` o texto en formato
#'   `"AAAA-MM-DD"`.
#' @param fecha_fin Fecha final del filtro (incluida). Acepta `NULL` (por defecto,
#'   sin límite final), un objeto `Date` o texto en formato `"AAAA-MM-DD"`.
#' @param subcarpetas Valor lógico que indica si también se revisan las
#'   subcarpetas. Por defecto es `TRUE`. Con `FALSE` se revisan únicamente la
#'   carpeta indicada y las escenas descomprimidas que estén directamente dentro de
#'   ella.
#'
#' @return Un `data.frame` ordenado por `fecha` y `escena`, con las columnas:
#'   \item{n}{Número entero de la escena, asignado antes de filtrar.}
#'   \item{fecha}{Fecha de adquisición (clase `Date`).}
#'   \item{satelite}{Programa satelital: `"Landsat"` o `"Sentinel-2"`.}
#'   \item{mision}{Satélite: `"L4"`, `"L5"`, `"L7"`, `"L8"`, `"L9"`, `"S2A"`,
#'   `"S2B"`, `"S2C"` o `"S2D"`.}
#'   \item{grupo}{Grupo de sensores compatibles: `"TM"`, `"ETM"`, `"OLI"` o `"S2"`.}
#'   \item{zona}{Path y row de Landsat (por ejemplo, `"026047"`) o tesela de
#'   Sentinel-2 (por ejemplo, `"T14QMG"`). En las tablas de resultados este dato se
#'   llama `zona_imagen`, y `zona` es el nombre del polígono.}
#'   \item{escena}{Identificador del producto (`LANDSAT_PRODUCT_ID` o
#'   `PRODUCT_URI`).}
#'   \item{formato}{`"carpeta"`, `"tar"`, `"zip"` o `"tar.gz"`.}
#'   \item{ruta}{Ruta completa, con separadores `/`.}
#'
#'   Si no se encuentran escenas válidas, o ninguna cumple los filtros, se devuelve
#'   la misma tabla con cero filas y los mismos tipos de columna.
#'
#' @export
#'
#' @examples
#' # Imágenes de ejemplo que vienen con el paquete
#' carpeta <- system.file("ejemplos", package = "Respectrales")
#'
#' # Todas las imágenes de la carpeta
#' tabla <- buscar_escenas(carpeta)
#' tabla[, c("n", "fecha", "mision", "zona", "formato")]
#'
#' # Solo Landsat, desde 2020
#' buscar_escenas(carpeta, sensor = "landsat", fecha_inicio = "2020-01-01")[, 1:6]
#'
#' \dontrun{
#' # Con imágenes propias se cambia la ruta por la de la carpeta
#' buscar_escenas("C:/imagenes")
#' }
buscar_escenas <- function(carpeta = getwd(), sensor = "todos",
                           fecha_inicio = NULL, fecha_fin = NULL,
                           subcarpetas = TRUE) {
  args <- validar_argumentos_buscar(
    carpeta      = carpeta,
    sensor       = sensor,
    fecha_inicio = fecha_inicio,
    fecha_fin    = fecha_fin,
    subcarpetas  = subcarpetas
  )

  rutas <- recolectar_rutas_candidatas(args$carpeta, args$subcarpetas)

  candidatos <- list()
  for (m_f in rutas$mtls) {
    cand <- inspeccionar_carpeta_landsat(m_f)
    if (!is.null(cand)) {
      candidatos[[length(candidatos) + 1L]] <- cand
    }
  }
  total_comp <- length(rutas$tars) + length(rutas$zips)
  idx_comp <- 0L
  for (t_f in rutas$tars) {
    idx_comp <- idx_comp + 1L
    cands <- inspeccionar_tar_landsat(
      ruta_tar = t_f,
      indice   = idx_comp,
      total    = total_comp
    )
    if (length(cands) > 0L) {
      candidatos <- c(candidatos, cands)
    }
  }
  for (x_f in rutas$xmls_2a) {
    cand <- inspeccionar_carpeta_s2(x_f)
    if (!is.null(cand)) {
      candidatos[[length(candidatos) + 1L]] <- cand
    }
  }
  for (x1c in rutas$xmls_1c) {
    nombre_visible <- paste0(basename(dirname(x1c)), "/", basename(x1c))
    avisar(
      "Se omiti\u00f3 ", nombre_visible,
      " porque es un producto Sentinel-2 Level-1C (sin correcci\u00f3n atmosf\u00e9rica). ",
      "Descarga el producto Level-2A."
    )
  }
  for (z_f in rutas$zips) {
    idx_comp <- idx_comp + 1L
    cands <- inspeccionar_zip_s2(
      ruta_zip = z_f,
      indice   = idx_comp,
      total    = total_comp
    )
    if (length(cands) > 0L) {
      candidatos <- c(candidatos, cands)
    }
  }

  todas <- deduplicar_y_ordenar_escenas(candidatos)
  res <- filtrar_tabla_escenas(
    tabla        = todas,
    sensor       = args$sensor,
    fecha_inicio = args$fecha_inicio,
    fecha_fin    = args$fecha_fin
  )

  informar_resumen_escenas(
    carpeta_norm     = args$carpeta,
    total_sin_filtro = nrow(todas),
    tabla_final      = res
  )

  res
}

#' Crear una tabla vacía de escenas conservando los tipos de columna
#'
#' @return `data.frame` con cero filas y las nueve columnas estándar.
#' @noRd
tabla_escenas_vacia <- function() {
  data.frame(
    n        = integer(0),
    fecha    = as.Date(character(0)),
    satelite = character(0),
    mision   = character(0),
    grupo    = character(0),
    zona     = character(0),
    escena   = character(0),
    formato  = character(0),
    ruta     = character(0),
    stringsAsFactors = FALSE
  )
}

#' Validar una fecha de filtro de `buscar_escenas()`
#'
#' @param valor Valor ingresado (`NULL`, `Date`, `POSIXt` o texto `"AAAA-MM-DD"`).
#' @param nombre_arg Nombre del argumento para los mensajes de error.
#' @return Objeto `Date` de longitud 1 o `NULL`.
#' @noRd
validar_fecha_filtro <- function(valor, nombre_arg) {
  if (is.null(valor)) {
    return(NULL)
  }
  if (inherits(valor, "Date")) {
    if (length(valor) != 1L || is.na(valor)) {
      detener(
        paste0("El argumento '", nombre_arg, "' debe ser una sola fecha v\u00e1lida."),
        "Usa NULL, una fecha de R o texto en formato \"AAAA-MM-DD\"."
      )
    }
    return(valor)
  }
  if (inherits(valor, "POSIXt")) {
    if (length(valor) != 1L || is.na(valor)) {
      detener(
        paste0("El argumento '", nombre_arg, "' debe ser una sola fecha v\u00e1lida."),
        "Usa NULL, una fecha de R o texto en formato \"AAAA-MM-DD\"."
      )
    }
    return(as.Date(valor))
  }
  if (is.character(valor) && length(valor) == 1L && !is.na(valor)) {
    txt <- trimws(valor)
    if (grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", txt)) {
      fecha <- suppressWarnings(as.Date(txt, format = "%Y-%m-%d"))
      if (!is.na(fecha) && identical(format(fecha, "%Y-%m-%d"), txt)) {
        return(fecha)
      }
    }
    detener(
      paste0("No entend\u00ed la fecha en '", nombre_arg, "': \"", valor, "\"."),
      "Usa el formato \"AAAA-MM-DD\", por ejemplo \"2024-03-15\"."
    )
  }
  detener(
    paste0("No entend\u00ed el valor de '", nombre_arg, "'."),
    "Usa NULL, una fecha de R o texto en formato \"AAAA-MM-DD\"."
  )
}

#' Validar y normalizar los argumentos de `buscar_escenas()`
#'
#' @return Lista con `carpeta`, `sensor`, `fecha_inicio`, `fecha_fin` y
#'   `subcarpetas` validados.
#' @noRd
validar_argumentos_buscar <- function(carpeta, sensor, fecha_inicio, fecha_fin,
                                      subcarpetas) {
  if (!is.character(carpeta) || length(carpeta) != 1L || is.na(carpeta) ||
      !nzchar(trimws(carpeta))) {
    detener(
      "El argumento 'carpeta' debe ser una sola ruta de texto.",
      "Indica la ruta de una carpeta que exista."
    )
  }
  if (!dir.exists(carpeta)) {
    detener(
      paste0("La carpeta no existe: ", carpeta, "."),
      "Revisa que la ruta est\u00e9 bien escrita y que la carpeta exista."
    )
  }

  if (!is.character(sensor) || length(sensor) != 1L || is.na(sensor)) {
    detener(
      "El argumento 'sensor' debe ser un texto.",
      "Usa \"todos\", \"landsat\" o \"sentinel2\"."
    )
  }
  sensor_norm <- tolower(trimws(sensor))
  if (!(sensor_norm %in% c("todos", "landsat", "sentinel2"))) {
    detener(
      paste0("El sensor \"", sensor, "\" no es v\u00e1lido."),
      "Usa \"todos\", \"landsat\" o \"sentinel2\"."
    )
  }

  f_ini <- validar_fecha_filtro(fecha_inicio, "fecha_inicio")
  f_fin <- validar_fecha_filtro(fecha_fin, "fecha_fin")
  if (!is.null(f_ini) && !is.null(f_fin) && f_ini > f_fin) {
    detener(
      paste0(
        "La fecha de inicio (", format(f_ini, "%Y-%m-%d"),
        ") es posterior a la fecha de fin (", format(f_fin, "%Y-%m-%d"), ")."
      ),
      "Verifica que 'fecha_inicio' sea anterior o igual a 'fecha_fin'."
    )
  }

  if (!is.logical(subcarpetas) || length(subcarpetas) != 1L || is.na(subcarpetas)) {
    detener(
      "El argumento 'subcarpetas' debe ser TRUE o FALSE.",
      "Usa TRUE para revisar tambi\u00e9n subcarpetas o FALSE para revisar solo la carpeta indicada."
    )
  }

  list(
    carpeta      = normalizePath(carpeta, winslash = "/", mustWork = TRUE),
    sensor       = sensor_norm,
    fecha_inicio = f_ini,
    fecha_fin    = f_fin,
    subcarpetas  = subcarpetas
  )
}

#' Recolectar rutas candidatas de metadatos y archivos comprimidos
#'
#' Ignora siempre las carpetas cuyo nombre comienza con `RES_`. Con
#' `subcarpetas = FALSE` revisa la carpeta raíz (incluyendo si ella misma es una
#' escena descomprimida) y las escenas descomprimidas ubicadas directamente en
#' sus subcarpetas inmediatas.
#'
#' @param carpeta_norm Ruta normalizada de la carpeta a revisar.
#' @param subcarpetas Lógico.
#' @return Lista con vectores ordenados: `mtls`, `tars`, `xmls_2a`, `xmls_1c` y
#'   `zips`.
#' @noRd
recolectar_rutas_candidatas <- function(carpeta_norm, subcarpetas) {
  if (isTRUE(subcarpetas)) {
    rel <- list.files(carpeta_norm, recursive = TRUE, full.names = FALSE)
    rel <- rel[!grepl("(^|/)RES_[^/]+/", rel)]
    archivos <- if (length(rel) > 0L) file.path(carpeta_norm, rel) else character(0)
    archivos_comprimidos <- archivos
  } else {
    entradas_raiz <- list.files(carpeta_norm, recursive = FALSE, full.names = TRUE)
    es_dir <- dir.exists(entradas_raiz)
    archivos_raiz <- entradas_raiz[!es_dir]
    subdirs <- entradas_raiz[es_dir]
    subdirs <- subdirs[!grepl("^RES_", basename(subdirs))]

    archivos_nivel1 <- character(0)
    for (sd in subdirs) {
      f_sd <- list.files(sd, recursive = FALSE, full.names = TRUE)
      f_sd <- f_sd[!dir.exists(f_sd)]
      if (length(f_sd) > 0L) {
        archivos_nivel1 <- c(archivos_nivel1, f_sd)
      }
    }

    archivos <- c(archivos_raiz, archivos_nivel1)
    archivos_comprimidos <- archivos_raiz
  }

  nombres_meta <- basename(archivos)
  nombres_comp <- basename(archivos_comprimidos)

  mtls <- sort(archivos[grepl("_MTL[.]txt$", nombres_meta, ignore.case = TRUE)])
  xmls_2a <- sort(archivos[grepl("^MTD_MSIL2A[.]xml$", nombres_meta, ignore.case = TRUE)])
  xmls_1c <- sort(archivos[grepl("^MTD_MSIL1C[.]xml$", nombres_meta, ignore.case = TRUE)])
  if (length(xmls_1c) > 0L && length(xmls_2a) > 0L) {
    xmls_1c <- xmls_1c[!(dirname(xmls_1c) %in% dirname(xmls_2a))]
  }

  tars <- sort(archivos_comprimidos[es_tar_landsat(nombres_comp)])
  zips <- sort(archivos_comprimidos[grepl("[.]zip$", nombres_comp, ignore.case = TRUE)])

  list(
    mtls    = mtls,
    tars    = tars,
    xmls_2a = xmls_2a,
    xmls_1c = xmls_1c,
    zips    = zips
  )
}

#' Deduplicar candidatos por identificador, ordenar y numerar
#'
#' @param candidatos Lista de listas devueltas por los inspectores.
#' @return `data.frame` con todas las escenas válidas deduplicadas y numeradas.
#' @noRd
deduplicar_y_ordenar_escenas <- function(candidatos) {
  if (!length(candidatos)) {
    return(tabla_escenas_vacia())
  }

  prioridades <- vapply(candidatos, `[[`, integer(1), "prioridad")
  rutas <- vapply(candidatos, `[[`, character(1), "ruta")
  candidatos <- candidatos[order(prioridades, rutas)]

  elegidos <- list()
  mapa_elegido <- list()

  for (cand in candidatos) {
    id <- cand$escena
    if (id %in% names(mapa_elegido)) {
      prev <- mapa_elegido[[id]]
      informar(
        "Escena repetida omitida (", cand$formato, ": ", basename(cand$ruta),
        "): ", id, " se conserva desde ", prev$formato,
        " (", basename(prev$ruta), ")."
      )
    } else {
      mapa_elegido[[id]] <- cand
      elegidos[[length(elegidos) + 1L]] <- cand
    }
  }

  fechas <- as.Date(
    vapply(elegidos, function(x) as.numeric(x$fecha), numeric(1)),
    origin = "1970-01-01"
  )
  grupos <- vapply(elegidos, `[[`, character(1), "grupo")
  satelites <- ifelse(grupos == "S2", "Sentinel-2", "Landsat")

  tabla <- data.frame(
    n        = integer(length(elegidos)),
    fecha    = fechas,
    satelite = satelites,
    mision   = vapply(elegidos, `[[`, character(1), "mision"),
    grupo    = grupos,
    zona     = vapply(elegidos, `[[`, character(1), "zona"),
    escena   = vapply(elegidos, `[[`, character(1), "escena"),
    formato  = vapply(elegidos, `[[`, character(1), "formato"),
    ruta     = vapply(elegidos, `[[`, character(1), "ruta"),
    stringsAsFactors = FALSE
  )

  ord <- order(tabla$fecha, tabla$escena)
  tabla <- tabla[ord, , drop = FALSE]
  tabla$n <- seq_len(nrow(tabla))
  rownames(tabla) <- as.character(tabla$n)
  tabla
}

#' Filtrar la tabla de escenas por sensor y rango de fechas conservando `n`
#'
#' @param tabla `data.frame` ya numerado.
#' @param sensor `"todos"`, `"landsat"` o `"sentinel2"`.
#' @param fecha_inicio `Date` o `NULL`.
#' @param fecha_fin `Date` o `NULL`.
#' @return `data.frame` filtrado con los mismos tipos de columna.
#' @noRd
filtrar_tabla_escenas <- function(tabla, sensor, fecha_inicio, fecha_fin) {
  if (!nrow(tabla)) {
    return(tabla)
  }

  conservar <- rep(TRUE, nrow(tabla))
  if (sensor == "landsat") {
    conservar <- conservar & (tabla$grupo %in% c("TM", "ETM", "OLI"))
  } else if (sensor == "sentinel2") {
    conservar <- conservar & (tabla$grupo == "S2")
  }
  if (!is.null(fecha_inicio)) {
    conservar <- conservar & (tabla$fecha >= fecha_inicio)
  }
  if (!is.null(fecha_fin)) {
    conservar <- conservar & (tabla$fecha <= fecha_fin)
  }

  res <- tabla[conservar, , drop = FALSE]
  rownames(res) <- as.character(res$n)
  res
}

#' Informar el avance al leer un archivo comprimido
#'
#' @param nombre Nombre del archivo comprimido.
#' @param indice Posición actual dentro del total de comprimidos, o `NULL`.
#' @param total Total de archivos comprimidos a leer, o `NULL`.
#' @param es_gz Lógico; si es `TRUE`, advierte que puede tardar más.
#' @return `NULL` invisible.
#' @noRd
informar_avance_comprimido <- function(nombre, indice = NULL, total = NULL,
                                       es_gz = FALSE) {
  prefijo <- if (!is.null(indice) && !is.null(total) && total > 0L) {
    pct <- as.integer(round(100 * indice / total))
    paste0("Leyendo ", indice, " de ", total, " (", pct, " %): ", nombre)
  } else {
    paste0("Leyendo ", nombre)
  }
  if (isTRUE(es_gz)) {
    informar(prefijo, " (archivo comprimido, puede tardar m\u00e1s)...")
  } else {
    informar(prefijo)
  }
}

#' Emitir el resumen final de escenas encontradas
#'
#' @param carpeta_norm Ruta normalizada de la carpeta revisada.
#' @param total_sin_filtro Total de escenas válidas antes de filtrar.
#' @param tabla_final Tabla devuelta al usuario.
#' @return `NULL` invisible.
#' @noRd
informar_resumen_escenas <- function(carpeta_norm, total_sin_filtro, tabla_final) {
  if (total_sin_filtro == 0L) {
    informar(
      "Revis\u00e9 la carpeta ", carpeta_norm,
      ". No encontr\u00e9 escenas Landsat ni Sentinel-2 v\u00e1lidas. ",
      "Revisa que la carpeta tenga archivos .zip, .tar, .tar.gz o carpetas con sus metadatos."
    )
    return(invisible(NULL))
  }

  n_final <- nrow(tabla_final)
  if (n_final == 0L) {
    etiqueta_tot <- if (total_sin_filtro == 1L) " escena" else " escenas"
    informar(
      "Revis\u00e9 la carpeta ", carpeta_norm,
      ". Encontr\u00e9 ", total_sin_filtro, etiqueta_tot,
      " en total, pero ninguna coincide con los filtros indicados."
    )
    return(invisible(NULL))
  }

  conteo <- table(tabla_final$mision)
  detalle <- paste(
    paste0(names(conteo), ": ", as.integer(conteo)),
    collapse = ", "
  )
  etiqueta_n <- if (n_final == 1L) " escena" else " escenas"
  informar(
    "Revis\u00e9 la carpeta ", carpeta_norm,
    ". Encontr\u00e9 ", n_final, etiqueta_n, " (", detalle, ")."
  )
  invisible(NULL)
}
