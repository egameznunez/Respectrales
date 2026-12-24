#' Mostrar un mensaje informativo al usuario
#'
#' Emite un mensaje informativo claro y sin tecnicismos usando [base::message()].
#'
#' @param ... Fragmentos de texto que se concatenan para formar el mensaje.
#'
#' @return Devuelve `NULL` de forma invisible.
#' @noRd
informar <- function(...) {
  texto <- paste0(..., collapse = "")
  message(texto)
  invisible(NULL)
}

#' Emitir una advertencia al usuario
#'
#' Emite una advertencia sobre algo que afecta el resultado sin mostrar la
#' llamada interna, usando [base::warning()].
#'
#' @param ... Fragmentos de texto que se concatenan para formar la advertencia.
#'
#' @return Devuelve `NULL` de forma invisible.
#' @noRd
avisar <- function(...) {
  texto <- paste0(..., collapse = "")
  warning(texto, call. = FALSE)
  invisible(NULL)
}

#' Detener la ejecución con un mensaje claro para el usuario
#'
#' Combina la descripción de qué ocurrió (`problema`) con la acción recomendada
#' (`solucion`) y detiene la ejecución usando `stop(..., call. = FALSE)`.
#'
#' @param problema Cadena de texto que explica qué pasó, sin tecnicismos.
#' @param solucion Cadena de texto que indica al usuario qué hacer para
#'   resolverlo. Si es `NULL` o está vacía, solo se muestra `problema`.
#'
#' @return No devuelve valor; interrumpe la ejecución con un error.
#' @noRd
detener <- function(problema, solucion = NULL) {
  problema <- trimws(paste0(problema, collapse = " "))

  if (!is.null(solucion)) {
    solucion <- trimws(paste0(solucion, collapse = " "))
  }

  if (is.null(solucion) || !nzchar(solucion)) {
    mensaje <- problema
  } else if (!nzchar(problema)) {
    mensaje <- solucion
  } else {
    separador <- if (grepl("[.!?:]$", problema)) " " else ". "
    mensaje <- paste0(problema, separador, solucion)
  }

  stop(mensaje, call. = FALSE)
}
