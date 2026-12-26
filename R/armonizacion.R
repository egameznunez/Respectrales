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
