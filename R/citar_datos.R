#' Citar las imágenes, los índices y los programas usados
#'
#' Genera los textos para citar en una tesis, un artículo o un mapa: la cita de las
#' imágenes, la atribución para mapas y figuras, la línea de crédito, las
#' referencias de los índices y la cita del paquete.
#'
#' Únicamente se utilizan los datos de las escenas, por lo que funciona aunque las
#' imágenes ya no estén en la carpeta. No necesita internet y no guarda archivos.
#'
#' El DOI de la ESA para Sentinel-2 corresponde a la Colección 1, que empieza en la
#' línea base 05.00. Por ende, las imágenes con una línea base anterior se citan sin
#' DOI.
#'
#' El formato puede cambiar según la escuela o la revista. Se puede modificar el
#' orden de los datos, pero deben conservarse el DOI y la atribución.
#'
#' @param escenas Por defecto es `NULL` y se obtienen las citas de todos los
#'   productos que usa el paquete, con `AAAA` donde va el año. También acepta la
#'   tabla de [buscar_escenas()] o el resultado de [leer_escenas()],
#'   [calcular_indices()] o [combinar_bandas()], completo o una parte.
#'
#' @return Una lista de clase `"citas"` con:
#'   \item{datos}{Cita de cada producto usado, sin repetir.}
#'   \item{atribucion}{Texto para mapas y figuras, uno por misión.}
#'   \item{credito}{Una línea de crédito para el pie del mapa.}
#'   \item{indices}{Referencias de los índices calculados; vacío si no hay índices.}
#'   \item{paquete}{Cita de Respectrales.}
#'   \item{programas}{R y `terra`, con la versión instalada.}
#'   \item{escenas}{`data.frame` con `escena`, `mision`, `fecha`, `zona` (path y row,
#'   o tesela) y `linea_base`.}
#'   \item{armonizacion}{Referencia del ajuste de Landsat 7. Solo existe si algún
#'   índice se ajustó con [procesar_multitemp()].}
#'   \item{texto}{Todo lo anterior por renglones, como se ve al imprimir.}
#'
#' @seealso [indices()] para consultar la referencia de cada índice.
#'
#' @export
#'
#' @examples
#' # Citas de todos los productos
#' citar_datos()
#'
#' # Solo las de las imágenes utilizadas (aquí, las de ejemplo)
#' carpeta <- system.file("ejemplos", package = "Respectrales")
#' tabla <- buscar_escenas(carpeta, sensor = "sentinel2")
#' citas <- citar_datos(tabla)
#' citas$datos
#' citas$credito
citar_datos <- function(escenas = NULL) {
  general <- is.null(escenas)
  tabla <- if (general) tabla_citas_general() else tabla_para_citar(escenas)
  usados <- if (general) character(0) else indices_para_citar(escenas)
  armo_citas <- if (general) character(0) else armonizacion_para_citar(escenas)

  grupos <- agrupar_para_citar(tabla)
  datos <- unique(unlist(lapply(grupos, `[[`, "cita"), use.names = FALSE))
  atribucion <- unlist(lapply(grupos, `[[`, "atribucion"), use.names = FALSE)
  paquete <- datos_paquete_cita()
  credito <- paste0(
    "Datos: ",
    paste(unique(unlist(lapply(grupos, `[[`, "credito"))), collapse = "; "),
    ". Proceso: Respectrales ", paquete$version, " (Gamez Nu\u00f1ez, ", paquete$anio, ")."
  )
  referencias <- vapply(catalogo_indices()[usados], `[[`, character(1), "referencia")
  if (length(usados)) {
    referencias <- stats::setNames(paste0(usados, ": ", referencias), usados)
  } else {
    referencias <- character(0)
  }

  salida <- list(
    datos      = datos,
    atribucion = atribucion,
    credito    = credito,
    indices    = referencias,
    paquete    = paquete$cita,
    programas  = programas_para_citar(),
    escenas    = if (general) tabla[0L, , drop = FALSE] else tabla
  )
  if (length(armo_citas)) {
    salida$armonizacion <- armo_citas
  }
  salida$texto <- texto_de_citas(salida, general)
  structure(salida, class = "citas")
}

#' Imprimir las citas
#'
#' @param x Objeto de clase `"citas"` devuelto por [citar_datos()].
#' @param ... Argumentos adicionales (no se usan).
#'
#' @return Devuelve `x` de forma invisible.
#' @export
print.citas <- function(x, ...) {
  cat(x$texto, sep = "\n")
  invisible(x)
}
