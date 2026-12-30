#' Procesar imágenes con ventanas, sin escribir código
#'
#' Guía el procesamiento de imágenes Sentinel-2 y Landsat por medio de ventanas, sin
#' necesidad de escribir código. Si no se pueden abrir ventanas, las mismas preguntas
#' se hacen en la consola.
#'
#' Las ventanas preguntan, en orden:
#'
#' 1. La carpeta donde están las imágenes.
#' 2. Las imágenes que se procesan, si hay más de una. Si se eligen imágenes Landsat
#'    de sensores distintos, se elige entre compararlas con [procesar_multitemp()] o
#'    crear solo sus imágenes de color.
#' 3. El recorte a un polígono (`.shp`, `.kml`, `.kmz` o `.gpkg`) o la imagen
#'    completa.
#' 4. Los índices o las familias de índices que se calculan, salvo que se pidan solo
#'    imágenes de color.
#' 5. Las imágenes de color: solo la de color verdadero, una o varias combinaciones
#'    más, o todas. Se describen en [combinar_bandas()].
#' 6. La carpeta donde se guardan los resultados.
#' 7. La confirmación, con un resumen de lo elegido.
#'
#' Al terminar, o si el proceso falla o se interrumpe, se muestra la instrucción
#' equivalente de [procesar_escenas()], [procesar_multitemp()] o [combinar_bandas()],
#' para copiarla y repetir el trabajo sin ventanas.
#'
#' Cancelar en cualquier paso detiene el asistente sin crear ni modificar archivos. Si
#' una ventana no aparece al frente, puede estar detrás de R o en la barra de tareas.
#' Para elegir varias opciones de una lista se hace clic en cada una, y con otro clic
#' se quitan.
#'
#' Al procesar un solo grupo de sensores siempre se crea la imagen de color verdadero,
#' y las demás combinaciones que se elijan se agregan a ella.
#'
#' Las imágenes de Landsat 4 a 9 pueden elegirse juntas aunque sean de sensores
#' distintos. Para calcular índices se comparan las fechas, con el ajuste de Landsat 7 y
#' sin imágenes de color. Para obtener solo imágenes de color se combinan las bandas de
#' todas en una vuelta, sin índices ni ajustes, debido a que los colores no se comparan
#' entre fechas.
#'
#' Para elegir meses, usar varios núcleos, combinar tres bandas
#' propias o reemplazar resultados con `sobrescribir = TRUE` se utilizan directamente
#' [procesar_escenas()] o [procesar_multitemp()].
#'
#' @note La instrucción debe ejecutarse sola, en su propia línea. Si se selecciona junto
#'   con las líneas que siguen en un script y el asistente pregunta en la consola, R
#'   toma esas líneas como respuestas.
#'
#' @return De forma invisible, el mismo resultado que [procesar_escenas()] o
#'   [procesar_multitemp()] (una lista con las tablas `resumen` y `estado`); el de
#'   [combinar_bandas()], si se piden solo imágenes de color, o `NULL` si se cancela o no se elige ninguna opción.
#'
#' @seealso [procesar_escenas()], [procesar_multitemp()], [buscar_escenas()],
#'   [indices()] y [combinar_bandas()].
#'
#' @export
#'
#' @examples
#' \dontrun{
#' procesar_interactivo()
#' }
procesar_interactivo <- function() {
  if (!isTRUE(hay_persona())) {
    detener(
      "procesar_interactivo() necesita a una persona que responda y R se est\u00e1 ejecutando solo.",
      "Abre R o RStudio y escribe procesar_interactivo(), o usa procesar_escenas()."
    )
  }

  elegido <- preguntar_todo()
  if (is.null(elegido)) {
    informar("No se proces\u00f3 nada: cancelaste o no elegiste ninguna opci\u00f3n.")
    return(invisible(NULL))
  }

  instruccion <- texto_comando(elegido)
  on.exit(
    informar(paste(
      c(
        "Para repetirlo sin ventanas, copia esto:",
        "",
        "library(Respectrales)",
        instruccion
      ),
      collapse = "\n"
    )),
    add = TRUE
  )

  res <- if (identical(elegido$funcion, "combinar_bandas")) {
    crear_solo_color(elegido$args)
  } else {
    do.call(elegido$funcion, elegido$args)
  }
  invisible(res)
}
