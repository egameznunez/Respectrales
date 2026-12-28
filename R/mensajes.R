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
  # La consola de R en Windows guarda los mensajes y los muestra tarde
  utils::flush.console()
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

#' Detener la ejecución enseñando a usar la función cuando falta un argumento obligatorio
#'
#' Genera automáticamente la firma de la función con [base::formals()] e
#' interrumpe la ejecución con `stop(..., call. = FALSE)` mostrando cuatro
#' líneas: qué argumento falta, `"Estructura:"` con sus valores por defecto,
#' `"Ejemplo:"` y `"Para ver la ayuda completa: ?funcion"`.
#'
#' @param funcion Nombre de la función exportada (cadena de texto, por ejemplo
#'   `"leer_escenas"`).
#' @param que_falta Cadena de texto sencilla que indica qué argumento falta.
#' @param ejemplo Cadena de texto con un ejemplo breve de llamada.
#' @param fn Objeto función opcional; por defecto se busca `funcion` desde el
#'   entorno que invoca.
#'
#' @return No devuelve valor; interrumpe la ejecución con un error.
#' @noRd
detener_argumento_obligatorio <- function(funcion, que_falta, ejemplo,
                                          fn = NULL) {
  if (is.null(fn)) {
    fn <- get(funcion, mode = "function", envir = parent.frame())
  }

  fmls <- formals(fn)
  nombres <- names(fmls)
  partes <- character(length(fmls))

  for (i in seq_along(fmls)) {
    val_txt <- paste(deparse(fmls[[i]], width.cutoff = 500L), collapse = " ")
    if (!nzchar(val_txt)) {
      partes[i] <- nombres[i]
    } else {
      partes[i] <- paste0(nombres[i], " = ", val_txt)
    }
  }

  estructura <- paste0(funcion, "(", paste(partes, collapse = ", "), ")")

  que_falta <- trimws(paste0(que_falta, collapse = " "))
  if (nzchar(que_falta) && !grepl("[.!?:]$", que_falta)) {
    que_falta <- paste0(que_falta, ".")
  }
  ejemplo <- trimws(paste0(ejemplo, collapse = " "))

  lineas <- c(
    que_falta,
    paste0("Estructura: ", estructura),
    paste0("Ejemplo: ", ejemplo),
    paste0("Para ver la ayuda completa: ?", funcion)
  )

  stop(paste(lineas, collapse = "\n"), call. = FALSE)
}
