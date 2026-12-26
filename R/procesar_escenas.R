#' Procesar una o muchas imágenes con una sola instrucción
#'
#' Hace todo el trabajo: busca las imágenes, las recorta a tu zona, calcula los
#' índices, revisa su confianza y guarda los mapas, la tabla, las citas y una
#' imagen de color. Es lo mismo que usar una por una [buscar_escenas()],
#' [leer_escenas()], [calcular_indices()], [diagnostico()], [resultados()] y
#' [combinar_bandas()], con los mismos valores.
#'
#' **Qué imágenes procesa.** Con `lotes = TRUE`, todas las de la carpeta. Para
#' elegir, usa el número que da [buscar_escenas()], la fecha o el nombre:
#' `lotes = c(1, 4)`, `lotes = "2025-03-08"`. El número cambia si agregas
#' imágenes a la carpeta; la fecha y el nombre, no.
#'
#' **Un solo tipo de sensor a la vez.** Los valores de sensores distintos no se
#' deben comparar sin armonizarlos. Landsat 4 y 5 van juntos, Landsat 8 y 9
#' también; Landsat 7 y Sentinel-2 van aparte. Si la carpeta los mezcla, la
#' función se detiene antes de calcular y te dice qué escribir en `lotes` para
#' cada grupo.
#'
#' **Imágenes vecinas.** No las une: si tu zona cae en dos imágenes del mismo día,
#' cada una da sus propios resultados con la parte que cubre.
#'
#' **Si algo falla o se interrumpe.** Una imagen dañada no detiene a las demás:
#' queda anotada con su motivo. Al repetir la misma instrucción solo se hacen
#' las que faltan. Una imagen cuenta como terminada si lo guardado corresponde a
#' lo que pides: mismos índices, polígono y opciones. Si no corresponde, no se
#' cambia nada y se te avisa; usa otra `carpeta_salida` o `sobrescribir = TRUE`.
#'
#' **Dónde queda todo.** Los mapas, en `RES_INDICES/` y las imágenes de color, en
#' `RES_COMPOSICIONES/`, con una carpeta por imagen; [resultados()] y
#' [combinar_bandas()] explican cada archivo. Con dos o más imágenes se agregan
#' en `RES_INDICES/`:
#'
#' - `lote_<fecha>_<hora>_resumen.csv`: los resultados de todas las fechas en una
#'   sola tabla, lista para graficar en Excel o en R.
#' - `lote_<fecha>_<hora>_estado.csv`: cómo le fue a cada imagen y por qué.
#'
#' **Espacio y memoria.** Procesa una imagen a la vez y borra sus archivos
#' temporales al terminarla. Con todos los índices, una imagen completa de
#' Sentinel-2 necesita unos 6 GB libres en el disco y 2 GB de memoria, y puede
#' tardar más de 10 minutos; una de Landsat, unos 2 GB de cada cosa y cerca de 5
#' minutos. Con un polígono tarda mucho menos. Con `nucleos = 2` o más procesa
#' varias al mismo tiempo, y cada una usa esa memoria. Windows puede preguntar si
#' permites que R use la red: es para comunicarse dentro de tu computadora y no
#' sale a internet.
#'
#' @param escenas Carpeta con las imágenes, rutas de archivos o la tabla de
#'   [buscar_escenas()]. Por defecto es la carpeta de trabajo de R.
#' @param poligono Tu zona de estudio: la ruta de un archivo `.shp`, `.kml`,
#'   `.kmz` o `.gpkg`, o el resultado de [leer_poligono()], que permite separar
#'   varias zonas. Por defecto es `NULL`: la imagen completa.
#' @param indices Por defecto es `"todos"` (vegetación y agua). También una
#'   familia (`"vegetacion"`, `"agua"`, `"manglares"`), un índice (`"NDVI"`) o
#'   varios. Consulta [indices()].
#' @param combinacion Imagen de color que se crea. Por defecto es
#'   `"color_verdadero"`. Acepta lo mismo que [combinar_bandas()], o `NULL` para
#'   no crear ninguna.
#' @param lotes Por defecto es `TRUE`: procesa todas las imágenes. También uno o
#'   varios números, fechas `"AAAA-MM-DD"` o nombres. Con `FALSE` procesa una
#'   sola; si hay varias, muestra la lista para que elijas y no procesa nada.
#' @param nucleos Por defecto es `1`. Cuántas imágenes se procesan al mismo
#'   tiempo.
#' @param carpeta_salida Carpeta donde se guarda todo. Por defecto es `NULL`:
#'   junto a cada imagen, nunca dentro de ella.
#' @param sobrescribir Por defecto es `FALSE`. Con `TRUE` vuelve a procesar todas
#'   las imágenes elegidas y reemplaza sus archivos.
#' @param ... Opciones de otras funciones, escritas con su nombre: `nir`,
#'   `excluir_aerosol`, `excluir_sin_clasificar` y `conservar_sombras` de
#'   [calcular_indices()]; `buffer_interno`, `min_pixeles_validos` y
#'   `min_porcentaje_valido` de [diagnostico()], y `ocho_bits` de
#'   [combinar_bandas()].
#'
#' @return De forma invisible, una lista con dos tablas:
#'   - `resumen`: la de [resultados()], con todas las imágenes, incluidas las que
#'     ya estaban terminadas. La columna `archivo` lleva la ruta de cada mapa.
#'   - `estado`: una fila por imagen con `n`, `fecha`, `mision`, `zona_imagen`,
#'     `escena`, `estado`, `detalle`, `avisos`, `carpeta` y `minutos`. El
#'     `estado` es `"lista"`, `"ya estaba"`, `"incompleta"` (se guardaron los
#'     índices, pero falló la imagen de color) o `"error"`.
#'
#'   Con `lotes = FALSE` y varias imágenes, la lista de imágenes.
#'
#' @seealso [buscar_escenas()] para ver qué imágenes hay y [resultados()] para
#'   conocer cada archivo.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Todas las imágenes de la carpeta, recortadas a una zona
#' procesar_escenas("C:/imagenes", poligono = "C:/lagos.gpkg", indices = "agua")
#'
#' # Solo una fecha, con otra carpeta para los resultados
#' procesar_escenas(
#'   "C:/imagenes",
#'   poligono = "C:/lagos.gpkg",
#'   lotes = "2025-03-08",
#'   carpeta_salida = "C:/resultados"
#' )
#'
#' # Guardar las tablas en R y ver cómo le fue a cada imagen
#' res <- procesar_escenas("C:/imagenes", indices = "NDVI")
#' res$estado
#' res$resumen
#' }
procesar_escenas <- function(escenas = getwd(), poligono = NULL,
                             indices = "todos", combinacion = "color_verdadero",
                             lotes = TRUE, nucleos = 1, carpeta_salida = NULL,
                             sobrescribir = FALSE, ...) {
  plan <- validar_argumentos_procesar(
    indices, combinacion, nucleos, carpeta_salida, sobrescribir, list(...)
  )
  validar_lotes(lotes)
  plan$zona <- resolver_poligono_entrada(poligono)

  entrada <- resolver_entrada_escenas(
    escenas,
    cache_tar = plan$cache$tar, cache_zip = plan$cache$zip, cache_mtl = plan$cache$mtl
  )
  tabla <- preparar_tabla_lote(entrada$tabla)
  if (identical(lotes, FALSE) && nrow(tabla) > 1L) {
    return(invisible(mostrar_lista_lote(tabla)))
  }
  tabla <- elegir_lotes(tabla, lotes)
  detener_si_mezcla_sensores(tabla)

  grupo <- tabla$grupo[1L]
  alcance <- informar_alcance_indices(plan$calculo, catalogo_indices(), tabla$grupo)
  plan$indices <- if (grupo == "S2") plan$calculo$seleccionados else alcance$indices_landsat
  if (!length(plan$indices)) {
    detener(
      paste0(paste(alcance$s2_por_nombre, collapse = " y "), " solo existe para Sentinel-2 y tus im\u00e1genes son Landsat."),
      "Indica al menos un \u00edndice disponible para Landsat; consulta indices()."
    )
  }
  informar_antes_de_procesar(tabla, plan)

  carpeta_nueva <- !is.null(carpeta_salida) && !dir.exists(trimws(carpeta_salida))
  if (!is.null(carpeta_salida)) {
    # Primero se crea: normalizePath() deja relativa una carpeta que no existe
    crear_carpeta_salida(trimws(carpeta_salida))
    carpeta_salida <- normalizePath(trimws(carpeta_salida), winslash = "/", mustWork = TRUE)
  }
  tareas <- preparar_tareas(tabla, plan$zona$sufijo, carpeta_salida)
  bases <- unique(vapply(tareas, `[[`, character(1), "base"))
  informar_restos_de_otra_sesion(tareas)

  on.exit(quitar_carpetas_vacias(c(
    file.path(bases, "RES_INDICES"), file.path(bases, "RES_COMPOSICIONES"),
    if (carpeta_nueva) carpeta_salida
  )), add = TRUE)

  hechas <- ejecutar_tareas(tareas, plan)
  estados <- vapply(hechas, `[[`, character(1), "estado")
  n_total <- length(tareas)

  if (all(estados == "error")) {
    if (n_total == 1L) detener(hechas[[1L]]$detalle)
    detener(
      paste0("No se pudo procesar ninguna de las ", n_total, " im\u00e1genes. La primera fall\u00f3 por esto:"),
      hechas[[1L]]$detalle
    )
  }

  resumen <- unir_resumenes(lapply(hechas, `[[`, "tabla"))
  estado <- tabla_de_estado(tareas, hechas)
  if (n_total > 1L) {
    guardar_tablas_lote(resumen, estado, carpeta_del_lote(bases, tareas, escenas))
    informar(texto_cierre_lote(estados))
  }
  informar_confianza_baja(resumen)
  avisar_pendientes(tareas, hechas, sobrescribir)

  class(resumen) <- c("diagnostico", "data.frame")
  invisible(list(resumen = resumen, estado = estado))
}
