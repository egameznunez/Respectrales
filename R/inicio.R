#' Texto breve que se muestra al cargar el paquete
#'
#' La confirmación va al final porque es lo que más se lee.
#'
#' @return Cadena de texto con el autor, el año, el comando para citarlo y la
#'   confirmación de que cargó, con la versión.
#' @noRd
texto_inicio <- function() {
  paquete <- datos_paquete_cita()
  paste0(
    "Por Gamez Nu\u00f1ez, E. J. (", paquete$anio, "). ",
    "Para citarlo: citation(\"Respectrales\")\n",
    "Respectrales ", paquete$version, " cargado correctamente."
  )
}

#' Mostrar el texto de inicio
#'
#' Se puede ocultar con `suppressPackageStartupMessages()`.
#'
#' @noRd
mostrar_inicio <- function() {
  packageStartupMessage(texto_inicio())
}

# R la llama al usar library(Respectrales)
.onAttach <- function(libname, pkgname) {
  mostrar_inicio()
}
