# Núcleos del procesador que ayudan a comprimir los mapas

#' Cuántas imágenes se procesan al mismo tiempo en esta tanda
#'
#' Lo anota `procesar_una_tarea()`, para que varios procesos de R no se peleen
#' por los mismos núcleos.
#' @noRd
.reparto_nucleos <- new.env(parent = emptyenv())
.reparto_nucleos$a_la_vez <- 1L

#' Núcleos para comprimir un mapa
#'
#' Reparte los núcleos entre las imágenes que se procesan a la vez y deja uno
#' libre para la computadora. Nunca usa más de cuatro. Solo cambia el tiempo: los
#' valores guardados son los mismos.
#'
#' @param hay Núcleos de la computadora; `NA` si no se sabe.
#' @param a_la_vez Imágenes que se procesan al mismo tiempo.
#' @return Entero de 1 a 4.
#' @noRd
hilos_para_comprimir <- function(hay = parallel::detectCores(),
                                 a_la_vez = .reparto_nucleos$a_la_vez) {
  if (is.na(hay)) {
    return(1L)
  }
  as.integer(max(1, min(4, hay %/% a_la_vez - 1)))
}

#' Opción de GDAL con los núcleos para comprimir
#'
#' @noRd
opcion_hilos <- function() {
  paste0("NUM_THREADS=", hilos_para_comprimir())
}
