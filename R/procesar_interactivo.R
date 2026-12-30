#' Procesar imágenes con ventanas, sin escribir código
#'
#' Guía el procesamiento de imágenes Sentinel-2 y Landsat por medio de ventanas, sin
#' necesidad de escribir código. Si no se pueden abrir ventanas, las mismas preguntas
#' se hacen en la consola.
#'
#' Las ventanas preguntan, en orden:
#'
#' 1. La carpeta donde están las imágenes.
#' 2. Las imágenes que se procesan, si hay más de una.
#' 3. Los índices, las combinaciones de bandas o ambos, en una misma lista: por familia,
#'    todas las combinaciones, o cada índice y cada combinación por separado. Las
#'    combinaciones se describen en [combinar_bandas()].
#' 4. El recorte a un polígono (`.shp`, `.kml`, `.kmz` o `.gpkg`) o la imagen
#'    completa.
#' 5. La carpeta donde se guardan los resultados.
#' 6. La confirmación, con un resumen de lo elegido.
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
#' Si solo se eligen combinaciones de bandas, se crean esas imágenes de color, sin
#' índices ni ajustes. En ese caso pueden juntarse imágenes de cualquier satélite, debido
#' a que los colores no se comparan entre fechas.
#'
#' Con los índices siempre se crea, además, la imagen de color verdadero. La excepción
#' son las imágenes Landsat de sensores distintos, cuyas fechas se comparan con
#' [procesar_multitemp()]: ahí solo se crean las combinaciones que se elijan.
#'
#' Para elegir meses, usar varios núcleos, combinar tres bandas propias o reemplazar
#' resultados con `sobrescribir = TRUE` se utilizan directamente [procesar_escenas()],
#' [procesar_multitemp()] o [combinar_bandas()].
#'
#' @note La instrucción debe ejecutarse sola, en su propia línea. Si se selecciona junto
#'   con las líneas que siguen en un script y el asistente pregunta en la consola, R
#'   toma esas líneas como respuestas.
#'
#' @return De forma invisible, el mismo resultado que [procesar_escenas()] o
#'   [procesar_multitemp()] (una lista con las tablas `resumen` y `estado`). Si se
#'   comparan fechas y se piden también combinaciones de bandas, la lista lleva además
#'   `composiciones`. Si solo se piden combinaciones, es el resultado de
#'   [combinar_bandas()], y es `NULL` si se cancela o no se elige ninguna opción.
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
  if (!is.null(elegido$color)) {
    res$composiciones <- crear_solo_color(elegido$color)
  }
  invisible(res)
}
