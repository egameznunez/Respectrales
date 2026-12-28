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
#' cada grupo. Para comparar varios años de Landsat, usa [procesar_multitemp()].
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
#' Sentinel-2 necesita unos 7 GB libres en el disco y una de Landsat, unos 3 GB.
#' Con un polígono necesita y tarda mucho menos. Con `nucleos = 2` o más, Windows
#' puede preguntar si permites que R use la red: es para comunicarse dentro de tu
#' computadora y no sale a internet.
#'
#' @section Cuánto tarda y qué computadora necesito:
#'
#' Estos tiempos son **orientativos**: cambian con el procesador, el disco, los
#' programas abiertos y la imagen. Son imágenes completas, con todos los índices
#' y la imagen de color verdadero, en una laptop con Windows 11, procesador AMD
#' Ryzen 7 5825U (8 núcleos), 16 GB de RAM y disco SSD, conectada a la corriente.
#'
#' | Qué se procesó | `nucleos` | Tiempo | Memoria que usó R |
#' |:---|:---|:---|:---|
#' | 1 Landsat 9 | 1 | 3 a 4 minutos | 1.6 GB |
#' | 1 Sentinel-2 | 1 | 7 a 8 minutos | 1.6 GB |
#' | 2 Landsat (8 y 9) | 1 | cerca de 7 minutos | 1.6 GB |
#' | 2 Landsat (8 y 9) | 2 | cerca de 4 minutos | 3.2 GB |
#'
#' `nucleos` es cuántas imágenes se procesan a la vez. **No acelera una sola
#' imagen**, y los mapas son los mismos con cualquier valor. Para elegirlo, mira
#' cuánta memoria RAM tienes *libre* (en Windows, en el Administrador de tareas)
#' y calcula unos 3 GB por cada imagen completa:
#'
#' | Memoria RAM libre | `nucleos` |
#' |:---|:---|
#' | Menos de 6 GB | 1 |
#' | De 6 a 12 GB | 2 |
#' | Más de 12 GB | 1 por cada 3 GB libres, sin pasar de los núcleos de tu procesador |
#'
#' Solo se midió hasta `nucleos = 2`; lo demás es un cálculo. Si tu computadora se
#' pone muy lenta, usa un número menor.
#'
#' Para tardar menos:
#'
#' - Usa un polígono de tu zona: es lo que más ayuda.
#' - Pide solo los índices que necesitas: `indices = c("NDVI", "NDWI")`.
#' - Si no quieres la imagen de color, escribe `combinacion = NULL`.
#' - Cierra otros programas, conecta la laptop a la corriente y guarda las
#'   imágenes en el disco interno, no en una USB.
#'
#' La tarjeta gráfica no se usa.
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
#' @seealso [procesar_interactivo()] para elegir todo con ventanas sin escribir
#'   código, [buscar_escenas()] para ver qué imágenes hay, [resultados()] para
#'   conocer cada archivo y [procesar_multitemp()] para comparar varias fechas de
#'   Landsat.
#'
#' @export
#'
#' @examples
#' # Imágenes de ejemplo que vienen con el paquete
#' carpeta <- system.file("ejemplos", package = "Respectrales")
#'
#' # Una Landsat 8, con dos índices y su imagen de color. Se guarda en una carpeta
#' # temporal; con tus datos, escribe la tuya
#' salida <- tempfile("resultados_")
#' res <- procesar_escenas(
#'   carpeta,
#'   poligono = file.path(carpeta, "zonas.gpkg"),
#'   indices = c("NDVI", "MNDWI"),
#'   lotes = "2020-03-10",
#'   carpeta_salida = salida
#' )
#' res$resumen[, c("fecha", "indice", "media", "confianza")]
#' res$estado[, c("fecha", "mision", "estado")]
#'
#' # Los archivos que quedaron
#' list.files(salida, recursive = TRUE)
#'
#' \dontrun{
#' # Con tus imágenes: todas las de la carpeta, recortadas a tu zona
#' procesar_escenas("C:/imagenes", poligono = "C:/lagos.gpkg", indices = "agua")
#'
#' # Dos imágenes al mismo tiempo, sin imagen de color
#' procesar_escenas("C:/imagenes", combinacion = NULL, nucleos = 2)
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

  procesar_tabla(tabla, plan, escenas, carpeta_salida, sobrescribir)
}
