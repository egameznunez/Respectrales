#' Validar el nombre del método de armonización
#'
#' Verifica que `metodo` sea una cadena única entre `"jensen2026"`,
#' `"roy2016"` y `"ninguno"`. Si no lo es, detiene la ejecución con un
#' mensaje claro para el usuario.
#'
#' @param metodo Cadena con el método de armonización solicitado.
#'
#' @return Devuelve `metodo` de forma invisible si es válido.
#' @noRd
validar_metodo_armonizacion <- function(metodo) {
  metodos_validos <- c("jensen2026", "roy2016", "ninguno")
  if (!is.character(metodo) || length(metodo) != 1L || is.na(metodo) ||
      !(metodo %in% metodos_validos)) {
    valor <- if (is.character(metodo) && length(metodo) == 1L && !is.na(metodo)) {
      paste0("\"", metodo, "\"")
    } else {
      "ese valor"
    }
    detener(
      paste0("No reconozco el m\u00e9todo de armonizaci\u00f3n ", valor),
      "Elige \"jensen2026\", \"roy2016\" o \"ninguno\"."
    )
  }
  invisible(metodo)
}

#' Obtener coeficientes de armonización de Landsat 7 (ETM+) hacia Landsat 8/9 (OLI)
#'
#' Devuelve las tablas de coeficientes con precisión completa para ajustar
#' Landsat 7 hacia Landsat 8 y 9 según el método indicado. Nunca incluye
#' polinomios por banda ni la dirección inversa (`L8_to_L7`).
#'
#' @param metodo Cadena con el método: `"jensen2026"`, `"roy2016"` o
#'   `"ninguno"`.
#'
#' @return Lista con dos elementos con nombre: `indice` (polinomios cúbicos
#'   `b0`, `b1`, `b2`, `b3` sobre el índice) y `banda` (rectas `b0`, `b1` por
#'   banda).
#' @noRd
coeficientes_armonizacion <- function(metodo) {
  validar_metodo_armonizacion(metodo)

  if (metodo == "ninguno") {
    return(list(
      indice = list(),
      banda = list()
    ))
  }

  if (metodo == "jensen2026") {
    # Fuente: Jensen et al. 2026, DOI 10.1088/1748-9326/aec6b3, archivo
    # conus-coefficients.csv de landsat-harmonization.earth (CC BY 4.0),
    # direccion L7_to_L8. Polinomio cubico y = b0 + b1*x + b2*x^2 + b3*x^3.
    indice <- list(
      NDVI = c(
        b0 = 0.0054707061849370575,
        b1 = 1.2289337840639405,
        b2 = -0.3196664815824306,
        b3 = 0.05754890717804528
      ),
      EVI = c(
        b0 = 0.017392331910862424,
        b1 = 1.08119520651411,
        b2 = -0.1660103303647702,
        b3 = 0.027096608540091438
      )
    )

    # Fuente: Jensen et al. 2026, DOI 10.1088/1748-9326/aec6b3, archivo
    # conus-coefficients.csv de landsat-harmonization.earth (CC BY 4.0),
    # direccion L7_to_L8. Recta por banda y = b0 + b1*x.
    banda <- list(
      azul  = c(b0 = 0.0017970652445072899, b1 = 0.8837077885716829),
      verde = c(b0 = 0.005391496327775858,  b1 = 0.9138923526235012),
      rojo  = c(b0 = 0.0012672091502530791, b1 = 0.9386995665209721),
      nir   = c(b0 = 0.026380730396490026,  b1 = 0.9407437632945115),
      swir1 = c(b0 = 0.016745357953014794,  b1 = 0.9271375191173314)
    )

    return(list(
      indice = indice,
      banda = banda
    ))
  }

  # Fuente: Roy et al. 2016, DOI 10.1016/j.rse.2015.12.024, tabla 2,
  # reflectancia de superficie, regresion OLS (ETM+ hacia OLI). Recta y = b0 + b1*x.
  banda_roy <- list(
    azul  = c(b0 = 0.0003, b1 = 0.8474),
    verde = c(b0 = 0.0088, b1 = 0.8483),
    rojo  = c(b0 = 0.0061, b1 = 0.9047),
    nir   = c(b0 = 0.0412, b1 = 0.8462),
    swir1 = c(b0 = 0.0254, b1 = 0.8937)
  )

  list(
    indice = list(),
    banda = banda_roy
  )
}

#' Determinar si las bandas negativas se recortan a cero antes de armonizar
#'
#' Devuelve `FALSE` para `"FAI"` y `"EVI"` (que conservan reflectancias
#' negativas) y `TRUE` para los índices normalizados y `"SAVI"`.
#'
#' @param indice Sigla del índice espectral.
#'
#' @return Valor lógico escalar (`TRUE` o `FALSE`).
#' @noRd
recortar_bandas_indice <- function(indice) {
  !(indice %in% c("FAI", "EVI"))
}

#' Ajustar valores de un índice espectral mediante polinomio cúbico
#'
#' Aplica `y = b0 + b1*x + b2*x^2 + b3*x^3` únicamente donde `x >= 0`. Los
#' valores negativos permanecen sin cambio y `NA` sigue siendo `NA`. Extrae los
#' coeficientes con doble corchete para no heredar sus nombres en el resultado.
#'
#' @param x Vector numérico con valores del índice sin armonizar.
#' @param b Vector numérico nombrado con `b0`, `b1`, `b2` y `b3`.
#'
#' @return Vector numérico de la misma longitud que `x`.
#' @noRd
ajustar_indice <- function(x, b) {
  if (!is.numeric(b) || !all(c("b0", "b1", "b2", "b3") %in% names(b))) {
    detener(
      "Los coeficientes del polinomio de armonizaci\u00f3n est\u00e1n incompletos.",
      "Deben incluir b0, b1, b2 y b3."
    )
  }

  out <- as.double(x)
  if (!is.null(names(x))) {
    names(out) <- names(x)
  }

  b0 <- b[["b0"]]
  b1 <- b[["b1"]]
  b2 <- b[["b2"]]
  b3 <- b[["b3"]]

  ok <- !is.na(out) & (out >= 0)
  if (any(ok)) {
    xk <- out[ok]
    out[ok] <- b0 + b1 * xk + b2 * (xk^2) + b3 * (xk^3)
  }

  out
}

#' Ajustar reflectancias por banda mediante regresión lineal
#'
#' Aplica la recta `y = b0 + b1*x` a cada banda de una lista nombrada, buscando
#' los coeficientes siempre por el nombre de la banda (nunca por posición).
#' Cuando `recortar = TRUE`, los valores negativos se llevan a `0` antes de
#' aplicar la recta. Extrae `b0` y `b1` con doble corchete para que sus nombres
#' no pasen al resultado.
#'
#' @param b_p Lista nombrada de vectores numéricos de reflectancia por banda.
#' @param metodo Cadena con el método: `"jensen2026"`, `"roy2016"` o
#'   `"ninguno"`.
#' @param recortar Lógico (`TRUE` o `FALSE`). Si es `TRUE`, lleva valores `< 0`
#'   a `0` antes de aplicar la recta.
#'
#' @return Lista nombrada con la misma estructura y orden que `b_p`.
#' @noRd
ajustar_bandas <- function(b_p, metodo, recortar) {
  validar_metodo_armonizacion(metodo)

  if (!is.logical(recortar) || length(recortar) != 1L || is.na(recortar)) {
    detener("El argumento 'recortar' debe ser TRUE o FALSE.")
  }

  if (!is.list(b_p)) {
    detener("Las bandas a armonizar deben entregarse en una lista con nombres.")
  }

  if (length(b_p) == 0L) {
    return(b_p)
  }

  nombres <- names(b_p)
  if (is.null(nombres) || any(is.na(nombres)) || any(!nzchar(nombres))) {
    detener(
      "Todas las bandas a armonizar deben tener nombre (por ejemplo, \"nir\" o \"rojo\")."
    )
  }

  if (metodo == "ninguno") {
    out_ninguno <- lapply(b_p, function(v) {
      vd <- as.double(v)
      if (!is.null(names(v))) {
        names(vd) <- names(v)
      }
      vd
    })
    return(out_ninguno)
  }

  rectas <- coeficientes_armonizacion(metodo)$banda
  out <- vector("list", length(b_p))
  names(out) <- nombres

  for (i in seq_along(b_p)) {
    nm <- nombres[[i]]
    recta <- rectas[[nm]]
    if (is.null(recta)) {
      detener(
        paste0("No hay coeficientes de armonizaci\u00f3n para la banda \"", nm, "\"."),
        "Las bandas compatibles son \"azul\", \"verde\", \"rojo\", \"nir\" y \"swir1\"."
      )
    }

    v <- as.double(b_p[[i]])
    if (!is.null(names(b_p[[i]]))) {
      names(v) <- names(b_p[[i]])
    }

    if (recortar) {
      neg <- !is.na(v) & (v < 0)
      if (any(neg)) {
        v[neg] <- 0
      }
    }

    b0 <- recta[["b0"]]
    b1 <- recta[["b1"]]
    out[[i]] <- b0 + b1 * v
  }

  out
}
