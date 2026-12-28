#' Procesar una o muchas imágenes con una sola instrucción
#'
#' Realiza el procesamiento completo: busca las imágenes, las recorta a la zona de
#' estudio, calcula los índices, revisa su confianza y guarda los mapas, la tabla, las
#' citas y una imagen de color. Equivale a usar una por una [buscar_escenas()],
#' [leer_escenas()], [calcular_indices()], [diagnostico()], [resultados()] y
#' [combinar_bandas()], con los mismos valores.
#'
#' Con `lotes = TRUE` se procesan todas las imágenes de la carpeta. Para elegir se
#' utiliza el número que da [buscar_escenas()], la fecha o el nombre; por ejemplo,
#' `lotes = c(1, 4)` o `lotes = "2025-03-08"`. El número cambia si se agregan imágenes
#' a la carpeta, mientras que la fecha y el nombre no.
#'
#' Las imágenes vecinas no se unen. Si la zona de estudio cae en dos imágenes del
#' mismo día, cada una entrega sus propios resultados con la parte que cubre.
#'
#' @section Tipos de sensor:
#'
#' Los valores de sensores distintos no deben compararse sin armonizarlos. Landsat 4 y
#' 5 se procesan juntos, al igual que Landsat 8 y 9; Landsat 7 y Sentinel-2 se
#' procesan aparte. Si la carpeta los mezcla, la función se detiene antes de calcular e
#' indica qué escribir en `lotes` para cada grupo. Para comparar varios años de
#' Landsat se utiliza [procesar_multitemp()].
#'
#' @section Errores e interrupciones:
#'
#' Una imagen dañada no detiene a las demás, sino que se registra con su motivo. Al
#' repetir la misma instrucción solo se procesan las que faltan. Una imagen se
#' considera terminada si lo guardado corresponde a lo que se pide: mismos índices,
#' polígono y opciones. Si no corresponde, no se cambia nada y se emite un aviso; en
#' ese caso se indica otra `carpeta_salida` o `sobrescribir = TRUE`.
#'
#' @section Archivos de salida:
#'
#' Los mapas se guardan en `RES_INDICES/` y las imágenes de color en
#' `RES_COMPOSICIONES/`, con una carpeta por imagen. Cada archivo se describe en
#' [resultados()] y [combinar_bandas()]. Con dos o más imágenes se agregan dos tablas
#' en `RES_INDICES/`: `lote_<fecha>_<hora>_resumen.csv`, con los resultados de todas
#' las fechas, y `lote_<fecha>_<hora>_estado.csv`, que indica cómo terminó cada imagen
#' y por qué.
#'
#' @section Espacio en disco:
#'
#' Las imágenes se procesan una a la vez y sus archivos temporales se borran al
#' terminar cada una. Con todos los índices, una imagen completa de Sentinel-2 necesita
#' unos 7 GB libres en el disco y una de Landsat, unos 3 GB. Con un polígono, tanto el
#' espacio como el tiempo son mucho menores.
#'
#' @section Tiempo de cálculo y memoria:
#'
#' Los tiempos de la tabla son orientativos, debido a que cambian con el procesador, el
#' disco, los programas abiertos y la imagen. Se midieron con imágenes completas, todos
#' los índices y la imagen de color verdadero, en una laptop con Windows 11, procesador
#' AMD Ryzen 7 5825U (8 núcleos), 16 GB de RAM y disco SSD, conectada a la corriente.
#'
#' | Imágenes procesadas | `nucleos` | Tiempo | Memoria usada por R |
#' |:---|:---|:---|:---|
#' | 1 Landsat 9 | 1 | 3 a 4 minutos | 1.6 GB |
#' | 1 Sentinel-2 | 1 | 7 a 8 minutos | 1.6 GB |
#' | 2 Landsat (8 y 9) | 1 | cerca de 7 minutos | 1.6 GB |
#' | 2 Landsat (8 y 9) | 2 | cerca de 4 minutos | 3.2 GB |
#'
#' El argumento `nucleos` indica cuántas imágenes se procesan a la vez. No acelera una
#' sola imagen y los mapas son los mismos con cualquier valor. Para elegirlo se revisa
#' la memoria RAM libre (en Windows, en el Administrador de tareas) y se consideran
#' unos 3 GB por cada imagen completa.
#'
#' | Memoria RAM libre | `nucleos` |
#' |:---|:---|
#' | Menos de 6 GB | 1 |
#' | De 6 a 12 GB | 2 |
#' | Más de 12 GB | 1 por cada 3 GB libres, sin pasar de los núcleos del procesador |
#'
#' Únicamente se midió hasta `nucleos = 2`; los demás valores son una estimación. Si la
#' computadora se vuelve muy lenta, conviene usar un número menor. Con dos o más
#' núcleos, Windows puede preguntar si se permite que R use la red; esto, debido a que
#' los procesos se comunican dentro de la misma computadora, sin salir a internet.
#'
#' El tiempo se reduce, sobre todo, al usar un polígono de la zona de estudio. También
#' ayuda pedir solo los índices necesarios, omitir la imagen de color con
#' `combinacion = NULL`, cerrar otros programas, conectar la laptop a la corriente y
#' guardar las imágenes en el disco interno en lugar de una memoria USB. La tarjeta
#' gráfica no se utiliza.
#'
#' @param escenas Carpeta con las imágenes, rutas de archivos o la tabla de
#'   [buscar_escenas()]. Por defecto es la carpeta de trabajo de R.
#' @param poligono Zona de estudio: la ruta de un archivo `.shp`, `.kml`, `.kmz` o
#'   `.gpkg`, o el resultado de [leer_poligono()], que permite separar varias zonas.
#'   Por defecto es `NULL`, la imagen completa.
#' @param indices Por defecto es `"todos"` (vegetación y agua). También acepta una
#'   familia (`"vegetacion"`, `"agua"`, `"manglares"`), un índice (`"NDVI"`) o varios.
#'   La lista se consulta con [indices()].
#' @param combinacion Imagen de color que se crea. Por defecto es
#'   `"color_verdadero"`. Acepta lo mismo que [combinar_bandas()], o `NULL` para no
#'   crear ninguna.
#' @param lotes Por defecto es `TRUE`, que procesa todas las imágenes. También acepta
#'   uno o varios números, fechas `"AAAA-MM-DD"` o nombres. Con `FALSE` se procesa una
#'   sola; si hay varias, se muestra la lista para elegir y no se procesa ninguna.
#' @param nucleos Número de imágenes que se procesan al mismo tiempo. Por defecto es
#'   `1`.
#' @param carpeta_salida Carpeta donde se guardan los resultados. Por defecto es
#'   `NULL`, junto a cada imagen y nunca dentro de ella.
#' @param sobrescribir Por defecto es `FALSE`. Con `TRUE` se vuelven a procesar todas
#'   las imágenes elegidas y se reemplazan sus archivos.
#' @param ... Opciones de otras funciones, escritas con su nombre: `nir`,
#'   `excluir_aerosol`, `excluir_sin_clasificar` y `conservar_sombras` de
#'   [calcular_indices()]; `buffer_interno`, `min_pixeles_validos` y
#'   `min_porcentaje_valido` de [diagnostico()], y `ocho_bits` de [combinar_bandas()].
#'
#' @return De forma invisible, una lista con dos tablas:
#'   \item{resumen}{La tabla de [resultados()], con todas las imágenes, incluidas las
#'   que ya estaban terminadas. La columna `archivo` contiene la ruta de cada mapa.}
#'   \item{estado}{Una fila por imagen con `n`, `fecha`, `mision`, `zona_imagen`,
#'   `escena`, `estado`, `detalle`, `avisos`, `carpeta` y `minutos`. El `estado` es
#'   `"lista"`, `"ya estaba"`, `"incompleta"` (se guardaron los índices, pero falló la
#'   imagen de color) o `"error"`.}
#'
#'   Con `lotes = FALSE` y varias imágenes se devuelve la lista de imágenes.
#'
#' @seealso [procesar_interactivo()] para elegir las opciones con ventanas,
#'   [buscar_escenas()] para ver qué imágenes hay, [resultados()] para conocer cada
#'   archivo y [procesar_multitemp()] para comparar varias fechas de Landsat.
#'
#' @export
#'
#' @examples
#' # Imágenes de ejemplo que vienen con el paquete
#' carpeta <- system.file("ejemplos", package = "Respectrales")
#'
#' # Una Landsat 8, con dos índices y su imagen de color. Se guarda en una carpeta
#' # temporal; con datos propios se indica otra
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
#' # Con imágenes propias: todas las de la carpeta, recortadas a la zona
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
