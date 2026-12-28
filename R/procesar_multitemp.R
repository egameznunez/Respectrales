#' Comparar varias fechas de Landsat con una sola instrucción
#'
#' Calcula los índices de varias imágenes Landsat, ajusta los de Landsat 7 para que se
#' parezcan a los de Landsat 8 y 9, y guarda los mapas y una tabla con todas las
#' fechas. Este ajuste se conoce como armonización; sin él, un cambio de satélite puede
#' parecer un cambio en el terreno.
#'
#' Conviene usar un polígono, debido a que los promedios corresponden únicamente a la
#' zona de estudio y se reducen el tiempo y el espacio en disco. Sin polígono se
#' compara cada imagen completa. También conviene elegir los mismos meses de cada año,
#' por ejemplo, `meses = c("febrero", "marzo")`, para no confundir la época de lluvias
#' o de secas con un cambio.
#'
#' La función solo acepta Landsat. Si entre las imágenes elegidas hay de Sentinel-2, se
#' detiene e indica qué escribir para usar solo las de Landsat. No crea imágenes de
#' color ni calcula tendencias o pruebas estadísticas.
#'
#' @section Índices que se ajustan:
#'
#' Únicamente se ajusta Landsat 7, en los siguientes índices: i) NDVI y EVI, sobre el
#' valor del índice con `"jensen2026"` y banda por banda con `"roy2016"`, y ii) GNDVI,
#' SAVI y NDMI, banda por banda. El ajuste de estos últimos no tiene validación
#' publicada.
#'
#' Landsat 8 y 9 son la referencia y no se modifican. Landsat 4 y 5 se calculan sin
#' ajuste y se emite un aviso. Los índices de agua y de manglares tampoco se ajustan.
#' Las máscaras no cambian, dado que los píxeles válidos se determinan con la imagen
#' original.
#'
#' @section Límites del ajuste:
#'
#' El ajuste reduce la diferencia promedio entre satélites, pero no corrige cada píxel.
#' En el NDVI, el error típico bajó de 0.060 a 0.048 (Jensen et al., 2026).
#'
#' Los coeficientes de Jensen et al. (2026) se obtuvieron en Estados Unidos, con
#' imágenes de abril a octubre de 2013 a 2021. Landsat 7 terminó su misión normal en
#' abril de 2022, por lo que sus imágenes posteriores se ajustan igual, pero con menos
#' respaldo. Por su parte, los coeficientes de Roy et al. (2016) son anteriores a la
#' Collection 2, que es la versión de las imágenes que usa este paquete.
#'
#' GNDVI, SAVI y NDMI ajustados no sirven sobre agua, debido a que el ajuste banda por
#' banda es para tierra.
#'
#' @section Ajuste experimental de agua:
#'
#' Los coeficientes no se obtuvieron para agua y pueden borrarla del mapa: en una imagen
#' real, los píxeles de agua con NDWI mayor que 0 bajaron de 54 % a 10 %. Por ende, este
#' ajuste está apagado. Para probarlo se escribe `armonizar_agua = "experimental"`; en
#' ese caso los resultados deben compararse siempre con los mapas sin ajuste, y no deben
#' usarse para medir agua ni para reportar resultados.
#'
#' @section Archivos de salida:
#'
#' Los resultados se guardan en `RES_MULTITEMP/`, aparte de `RES_INDICES/`, para no
#' confundir un mapa ajustado con uno sin ajustar. Dentro hay una carpeta por imagen, con
#' los archivos que se describen en [resultados()]. Con dos o más imágenes se agregan
#' `lote_<fecha>_<hora>_resumen.csv`, con los resultados de todas las fechas, y
#' `lote_<fecha>_<hora>_estado.csv`, que indica cómo terminó cada imagen y por qué.
#'
#' Una imagen dañada no detiene a las demás y, al repetir la misma instrucción, solo se
#' procesan las que faltan. Cada carpeta guarda un solo método; para comparar dos se
#' indica otra `carpeta_salida`.
#'
#' La tabla de resultados tiene cuatro columnas más que la de [resultados()]:
#'
#' | Columna | Contenido |
#' |:---|:---|
#' | `metodo_armonizacion` | El método que se pidió. |
#' | `armonizado` | `TRUE` si ese índice se ajustó en esa imagen. |
#' | `coeficientes_armonizacion` | Los coeficientes que se usaron. |
#' | `nota_armonizacion` | El ajuste realizado o el motivo por el que no se hizo. |
#'
#' @param escenas Carpeta con las imágenes, rutas de archivos o la tabla de
#'   [buscar_escenas()]. Por defecto es la carpeta de trabajo de R.
#' @param poligono Zona de estudio: la ruta de un archivo `.shp`, `.kml`, `.kmz` o
#'   `.gpkg`, o el resultado de [leer_poligono()], que permite separar varias zonas. Por
#'   defecto es `NULL`, la imagen completa. Sin polígono, si las imágenes son de lugares
#'   distintos, se avisa que esas filas no deben compararse.
#' @param indices Por defecto es `"todos"` (vegetación y agua). También acepta una
#'   familia (`"vegetacion"`, `"agua"`, `"manglares"`), un índice (`"NDVI"`) o varios.
#'   La lista se consulta con [indices()].
#' @param meses Meses que se comparan, con su nombre o su número:
#'   `c("febrero", "marzo")` o `c(2, 3)`. Por defecto es `NULL`, todos.
#' @param metodo Ajuste de Landsat 7. Por defecto es `"jensen2026"`, hecho para la
#'   Collection 2. También acepta `"roy2016"`, o `"ninguno"` para no ajustar.
#' @param armonizar_agua Por defecto es `FALSE`. Con `"experimental"` también se ajustan
#'   los índices de agua de Landsat 7; antes debe leerse la advertencia de la sección
#'   Ajuste experimental de agua.
#' @param carpeta_salida Carpeta donde se guardan los resultados. Por defecto es `NULL`,
#'   junto a cada imagen y nunca dentro de ella.
#' @param sobrescribir Por defecto es `FALSE`. Con `TRUE` se vuelven a procesar todas las
#'   imágenes elegidas y se reemplazan sus archivos.
#' @param ... Opciones escritas con su nombre: `lotes` y `nucleos`, como en
#'   [procesar_escenas()]; `excluir_aerosol` de [calcular_indices()], y
#'   `buffer_interno`, `min_pixeles_validos` y `min_porcentaje_valido` de
#'   [diagnostico()].
#'
#' @return De forma invisible, una lista con dos tablas, como en [procesar_escenas()]:
#'   \item{resumen}{Los resultados de todas las fechas, con las cuatro columnas de
#'   armonización.}
#'   \item{estado}{Una fila por imagen. El `estado` es `"lista"`, `"ya estaba"` o
#'   `"error"`.}
#'
#'   Con `lotes = FALSE` y varias imágenes se devuelve la lista de imágenes.
#'
#' @references
#' Jensen, E. R. et al. (2026). Cross-sensor differences in Landsat Collection 2
#' spectral vegetation indices alter environmental inference. *Environmental
#' Research Letters*, 21, 234033. \doi{10.1088/1748-9326/aec6b3}
#'
#' Roy, D. P. et al. (2016). Characterization of Landsat-7 to Landsat-8 reflective
#' wavelength and normalized difference vegetation index continuity. *Remote
#' Sensing of Environment*, 185, 57–70. \doi{10.1016/j.rse.2015.12.024}
#'
#' @seealso [procesar_escenas()] para procesar imágenes de un solo tipo de sensor, sin
#'   ajuste, y [buscar_escenas()] para ver qué imágenes hay.
#'
#' @export
#'
#' @examples
#' # Imágenes de ejemplo que vienen con el paquete: Landsat 7, 8 y 9
#' carpeta <- system.file("ejemplos", package = "Respectrales")
#' tabla <- buscar_escenas(carpeta, sensor = "landsat")
#' zonas <- leer_poligono(file.path(carpeta, "zonas.gpkg"), campo_id = "nombre")
#'
#' # Marzo de tres años. Se guarda en una carpeta temporal
#' res <- procesar_multitemp(
#'   tabla,
#'   poligono = zonas,
#'   indices = "NDVI",
#'   meses = "marzo",
#'   carpeta_salida = tempfile("resultados_")
#' )
#' bosque <- res$resumen[res$resumen$zona == "bosque", ]
#' bosque[, c("fecha", "mision", "media", "armonizado", "confianza")]
#'
#' # Graficar el cambio del bosque: en 2025 se quemó una parte
#' plot(bosque$fecha, bosque$media, type = "b", ylim = c(0, 1),
#'      xlab = "Fecha", ylab = "NDVI promedio")
#'
#' \dontrun{
#' # Con imágenes propias: febrero y marzo de todos los años
#' procesar_multitemp(
#'   "C:/imagenes",
#'   poligono = "C:/bosque.gpkg",
#'   indices = "vegetacion",
#'   meses = c("febrero", "marzo")
#' )
#'
#' # Con los coeficientes de Roy et al. (2016), en otra carpeta
#' procesar_multitemp(
#'   "C:/imagenes",
#'   poligono = "C:/bosque.gpkg",
#'   indices = "NDVI",
#'   metodo = "roy2016",
#'   carpeta_salida = "C:/resultados_roy"
#' )
#' }
procesar_multitemp <- function(escenas = getwd(), poligono = NULL,
                               indices = "todos", meses = NULL,
                               metodo = "jensen2026", armonizar_agua = FALSE,
                               carpeta_salida = NULL, sobrescribir = FALSE, ...) {
  cfg <- validar_argumentos_multitemp(
    indices        = indices,
    meses          = meses,
    metodo         = metodo,
    armonizar_agua = armonizar_agua,
    carpeta_salida = carpeta_salida,
    sobrescribir   = sobrescribir,
    extra          = list(...)
  )
  plan <- cfg$plan
  lotes <- cfg$lotes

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
  tabla <- filtrar_por_meses(tabla, cfg$meses_num)
  detener_si_hay_sentinel2(tabla)

  emitir_avisos_multitemp(tabla, plan, metodo, armonizar_agua)

  procesar_tabla(
    tabla          = tabla,
    plan           = plan,
    escenas        = escenas,
    carpeta_salida = carpeta_salida,
    sobrescribir   = sobrescribir,
    raiz           = "RES_MULTITEMP"
  )
}
