#' Texto breve que se muestra al cargar el paquete
#'
#' @return Cadena de texto con la versión, el autor y el comando para citarlo.
#' @noRd
texto_inicio <- function() {
  paste0(
    "Respectrales ", as.character(utils::packageVersion("Respectrales")),
    ", de Emmanuel Gamez Nu\u00f1ez\n",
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
