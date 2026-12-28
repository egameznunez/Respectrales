#' Guardar los índices, su tabla de resultados y las citas
#'
#' Guarda en la computadora lo que se calculó con [calcular_indices()]: un mapa por
#' índice con sus colores para QGIS, las capas de calidad, la tabla de [diagnostico()] y
#' el texto para citar. Mientras no se use esta función, los mapas son temporales y se
#' pierden al cerrar R.
#'
#' Con `sobrescribir = FALSE`, si ya existe alguno de los archivos de una escena, no se
#' guarda ninguno de esa escena, con el fin de no mezclar los mapas de un cálculo con la
#' tabla de otro. Para tener vegetación y agua en la misma carpeta deben calcularse
#' juntas.
#'
#' El NDVI usa la escala de colores de agua cuando se calculó con índices de agua y sin
#' otros de vegetación; en los demás casos usa la de vegetación. Los colores ayudan a
#' ver el mapa, pero no representan clases ni umbrales.
#'
#' @section Archivos de salida:
#'
#' Los archivos se guardan en `RES_INDICES/`, con una carpeta por escena. Su nombre se
#' forma con la fecha, la misión, el path y row o la tesela, y un sufijo: el nombre del
#' archivo del polígono (hasta 15 caracteres) si se indicó su ruta, o `recorte` si se
#' indicó el resultado de [leer_poligono()]. Sin polígono no hay sufijo. Por ejemplo,
#' `RES_INDICES/20250308_L8_020049_lagos/` puede contener:
#'
#' | Archivo | Contenido |
#' |:---|:---|
#' | `20250308_L8_NDVI_30m.tif` | El mapa del índice. Fuera del polígono y donde el píxel se excluyó no hay dato. |
#' | `20250308_L8_NDVI_30m.qml` | Los colores. QGIS los aplica si el archivo está junto al mapa y con el mismo nombre. |
#' | `20250308_L8_NDVI_30m.tif.aux.xml` | Las estadísticas del mapa y su procedencia. |
#' | `20250308_L8_REFL_NEGATIVA_30m.tif` | Las bandas con reflectancia negativa en cada píxel. |
#' | `20250308_L8_AEROSOL_ALTO_30m.tif` | Aerosol en Landsat 8 y 9 (1 es aerosol alto). En las demás misiones, `..._AEROSOL_30m.tif` (opacidad, Landsat 4, 5 y 7) o `..._AEROSOL_20m.tif` (espesor óptico, Sentinel-2). |
#' | `20250308_L8_resumen.csv` | La tabla de [diagnostico()] con los datos del cálculo. |
#' | `20250308_L8_CITA.txt` | El texto de [citar_datos()]. |
#'
#' Las capas de reflectancia negativa y de aerosol también se guardan con sus archivos
#' `.qml` y `.tif.aux.xml`.
#'
#' El archivo `.csv` se abre en Excel; en R se lee con
#' `read.csv(archivo, fileEncoding = "UTF-8-BOM")`. En QGIS solo se agregan los archivos
#' `.tif`.
#'
#' @param indices Resultado de [calcular_indices()], completo o una parte.
#' @param carpeta_salida Carpeta donde se crea `RES_INDICES/`. Por defecto es `NULL`,
#'   junto a cada imagen y nunca dentro de ella.
#' @param sobrescribir Por defecto es `FALSE`. Con `TRUE` se reemplazan los archivos que
#'   se llamen igual.
#' @param ... Argumentos de [diagnostico()] para la tabla: `buffer_interno` (por defecto
#'   `0`), `min_pixeles_validos` (`30`) y `min_porcentaje_valido` (`50`).
#'
#' @return De forma invisible, la tabla de [diagnostico()] de lo que se guardó, con la
#'   columna `archivo` (ruta de cada mapa) y las del cálculo: `bandas`,
#'   `conversion_reflectancia` (`multiplicador/suma` por banda), `longitudes_fai_nm`,
#'   `excluir_aerosol`, `excluir_sin_clasificar`, `conservar_sombras`,
#'   `denominador_minimo`, `min_pixeles_validos`, `min_porcentaje_valido`,
#'   `area_poligono_ha`, `linea_base`, `version_paquete`, `cita_datos` y `atribucion`.
#'
#' @seealso [calcular_indices()], [diagnostico()], [citar_datos()] y [combinar_bandas()],
#'   que guarda sus propias imágenes.
#'
#' @export
#'
#' @examples
#' # Imágenes de ejemplo que vienen con el paquete
#' carpeta <- system.file("ejemplos", package = "Respectrales")
#' zonas <- leer_poligono(file.path(carpeta, "zonas.gpkg"), campo_id = "nombre")
#' tabla <- buscar_escenas(carpeta)
#' esc <- leer_escenas(tabla[tabla$mision == "L8", ], poligono = zonas)
#' res <- calcular_indices(esc, "NDVI")
#'
#' # Se guarda en una carpeta temporal; con datos propios se indica otra
#' salida <- tempfile("resultados_")
#' guardado <- resultados(res, carpeta_salida = salida)
#' guardado[, c("fecha", "zona", "indice", "media", "confianza")]
#' list.files(salida, recursive = TRUE)
#'
#' \dontrun{
#' # Con imágenes propias, reemplazando lo anterior
#' resultados(res, carpeta_salida = "C:/proyecto/resultados", sobrescribir = TRUE)
#' }
resultados <- function(indices, carpeta_salida = NULL, sobrescribir = FALSE, ...) {
  if (missing(indices)) {
    detener_argumento_obligatorio(
      funcion   = "resultados",
      que_falta = "Falta indicar 'indices' (el resultado devuelto por calcular_indices()).",
      ejemplo   = "resultados(mis_indices, carpeta_salida = \"C:/resultados\")"
    )
  }
  lista <- validar_indices_calculados(indices, "resultados()")
  validar_argumentos_guardar(guardar = TRUE, carpeta_salida = carpeta_salida)
  if (!is.logical(sobrescribir) || length(sobrescribir) != 1L || is.na(sobrescribir)) {
    detener("El argumento 'sobrescribir' debe ser TRUE o FALSE.")
  }
  extra <- list(...)
  permitidos <- c("buffer_interno", "min_pixeles_validos", "min_porcentaje_valido")
  if (length(extra) && (is.null(names(extra)) || !all(names(extra) %in% permitidos) ||
                        anyDuplicated(names(extra)))) {
    detener(
      "resultados() recibi\u00f3 un argumento que no conoce.",
      paste0(
        "Adem\u00e1s de 'indices', 'carpeta_salida' y 'sobrescribir', solo acepta '",
        paste(permitidos, collapse = "', '"), "'. Escr\u00edbelos con su nombre, por ejemplo: buffer_interno = 1."
      )
    )
  }
  opciones <- do.call(validar_argumentos_diagnostico, extra)

  if (any(vapply(lista, function(e) identical(e$meta$grupo, "S2") && is.null(e$poligono), logical(1)))) {
    informar(
      "Hay im\u00e1genes Sentinel-2 completas, sin pol\u00edgono: cada \u00edndice de 10 m puede ocupar cerca de 400 MB."
    )
  }

  # Se calcula una sola vez: normalizePath() puede dar otro texto para la misma
  # carpeta cuando la primera escena ya la creó.
  base_salida <- if (!is.null(carpeta_salida)) {
    normalizePath(trimws(carpeta_salida), winslash = "/", mustWork = FALSE)
  }
  n_total <- length(lista)
  carpetas_usadas <- character(0)
  partes <- vector("list", n_total)

  for (i in seq_len(n_total)) {
    esc <- lista[[i]]
    informar(
      "Guardando ", i, " de ", n_total, " (", as.integer(round(100 * i / n_total)), " %): ",
      esc$meta$escena
    )
    guardar_una <- function() {
      base <- if (is.null(base_salida)) dirname(esc$meta$ruta) else base_salida
      nombres <- nombres_salida_escena(esc$meta, sufijo_de_escena(esc))
      destino <- file.path(base, "RES_INDICES", nombres$subcarpeta, fsep = "/")
      if (destino %in% carpetas_usadas) {
        detener(
          paste0(
            "Otra de las escenas tiene la misma fecha, misi\u00f3n y zona (",
            nombres$subcarpeta, "), y sus archivos se llamar\u00edan igual."
          ),
          "Gu\u00e1rdala aparte, con otra 'carpeta_salida'."
        )
      }
      carpetas_usadas <<- c(carpetas_usadas, destino)
      guardar_resultados_escena(esc, destino, nombres$prefijo, sobrescribir, opciones)
    }
    tabla <- if (n_total == 1L) {
      guardar_una()
    } else {
      tryCatch(guardar_una(), error = function(e) {
        avisar("No se guard\u00f3 la escena ", esc$meta$escena, ": ", conditionMessage(e))
        NULL
      })
    }
    if (!is.null(tabla)) partes[[i]] <- tabla
  }

  tabla <- do.call(rbind, partes)
  if (is.null(tabla)) {
    detener("No se guard\u00f3 ninguna escena.", "Revisa los avisos anteriores.")
  }
  rownames(tabla) <- NULL
  informar_confianza_baja(tabla)
  class(tabla) <- c("diagnostico", "data.frame")
  invisible(tabla)
}
