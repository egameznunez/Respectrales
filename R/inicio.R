#' Texto breve que se muestra al cargar el paquete
#'
#' @return Cadena de texto con la versión, el autor, el año y el comando para citarlo.
#' @noRd
texto_inicio <- function() {
  paquete <- datos_paquete_cita()
  paste0(
    "Respectrales ", paquete$version,
    " por Gamez Nu\u00f1ez, E. J. (", paquete$anio, ")\n",
    "Para citarlo: citation(\"Respectrales\")"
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
