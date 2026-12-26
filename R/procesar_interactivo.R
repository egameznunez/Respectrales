#' Procesar imágenes con ventanas, sin escribir código
#'
#' Guía paso a paso con ventanas para procesar imágenes Sentinel-2 y Landsat sin
#' escribir código. Si no se pueden abrir ventanas, hace las mismas preguntas en
#' la consola.
#'
#' **Pasos que sigue.** Pregunta en orden:
#' 1. La carpeta donde están tus imágenes.
#' 2. Qué imágenes procesar (si hay más de una). Si eliges Landsat de sensores
#'    distintos, ofrece compararlos con [procesar_multitemp()].
#' 3. Si recortar a un polígono (`.shp`, `.kml`, `.kmz` o `.gpkg`) o usar la
#'    imagen completa.
#' 4. Qué índices o familias de índices calcular.
#' 5. Dónde guardar los resultados (junto a las imágenes o en otra carpeta).
#' 6. Un resumen para confirmar antes de empezar.
#'
#' Al terminar —o aunque algo falle o se interrumpa el proceso— muestra la
#' instrucción equivalente de [procesar_escenas()] o [procesar_multitemp()] para
#' que puedas copiarla y repetir el trabajo sin ventanas.
#'
#' **Cómo usar las ventanas.** Cancelar en cualquier paso detiene el asistente
#' sin crear ni modificar ningún archivo. Si al abrir una ventana no la ves al
#' frente, búscala detrás de R o en la barra de tareas. En Windows, para elegir
#' varias opciones de una lista mantén presionada la tecla `Ctrl` y haz clic en
#' cada una; en Linux (Tcl/Tk), haz clic en cada opción y otro clic para
#' quitarla.
#'
#' **Imagen de color y otras opciones.** Cuando procesa un solo grupo de
#' sensores con [procesar_escenas()], crea además la imagen de color verdadero
#' (`"color_verdadero"`). Al comparar sensores distintos de Landsat con
#' [procesar_multitemp()], no crea imágenes de color. Para opciones adicionales
#' —elegir meses específicos, usar varios núcleos, pedir otras imágenes de color
#' o volver a hacer resultados con `sobrescribir = TRUE`— usa directamente
#' [procesar_escenas()] o [procesar_multitemp()].
#'
#' **Ejecútala sola.** Corre `procesar_interactivo()` en su propia línea, nunca
#' seleccionada junto con las líneas que siguen en un script: si el asistente
#' pregunta en la consola, R tomaría esas líneas siguientes como respuestas.
#'
#' @return De forma invisible, el mismo resultado que [procesar_escenas()] o
#'   [procesar_multitemp()] (una lista con las tablas `resumen` y `estado`), o
#'   `NULL` si cancelas o no eliges ninguna opción.
#'
#' @seealso [procesar_escenas()], [procesar_multitemp()], [buscar_escenas()] y
#'   [indices()].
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

  res <- do.call(elegido$funcion, elegido$args)
  invisible(res)
}
