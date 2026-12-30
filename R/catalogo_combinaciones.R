#' Catálogo interno de composiciones de color
#'
#' Única definición de las combinaciones de `combinar_bandas()`. Las bandas van
#' por nombre y en orden rojo, verde y azul; el código de cada sensor sale de
#' `meta$bandas`.
#'
#' @return Lista nombrada de vectores de tres nombres de banda.
#' @noRd
catalogo_combinaciones <- function() {
  list(
    color_verdadero   = c("rojo", "verde", "azul"),
    infrarrojo        = c("nir", "rojo", "verde"),
    urbano            = c("swir2", "swir1", "rojo"),
    vegetacion_ciudad = c("swir1", "nir", "azul"),
    incendios         = c("swir2", "nir", "rojo")
  )
}

#' Nombre y descripción corta de cada combinación
#'
#' Textos de la lista de `procesar_interactivo()`. Resumen de la tabla de
#' `?combinar_bandas`.
#'
#' @return Vector de texto con los mismos nombres que `catalogo_combinaciones()`.
#' @noRd
descripciones_combinaciones <- function() {
  c(
    color_verdadero   = "color verdadero - como se ve desde el aire",
    infrarrojo        = "falso color (infrarrojo) - la vegetaci\u00f3n se ve roja",
    urbano            = "urbano - lo construido se ve claro, gris o rosado",
    vegetacion_ciudad = "vegetaci\u00f3n y ciudad - la vegetaci\u00f3n se ve verde brillante",
    incendios         = "incendios - lo quemado hace poco se ve rojo o caf\u00e9 rojizo"
  )
}

#' Bandas que se pueden usar en una combinación propia
#'
#' @return Lista con `comunes` y `solo_s2`.
#' @noRd
bandas_combinables <- function() {
  list(
    comunes = c("azul", "verde", "rojo", "nir", "swir1", "swir2"),
    solo_s2 = c("borde_rojo", "nir_estrecho")
  )
}

#' Interpretar el argumento `combinacion`
#'
#' @param combinacion Valor entregado por el usuario.
#' @return Lista nombrada por combinación con sus tres bandas y el atributo
#'   `propia` (`TRUE` si son tres bandas que no están en el catálogo).
#' @noRd
resolver_combinacion <- function(combinacion) {
  catalogo <- catalogo_combinaciones()
  bandas <- unlist(bandas_combinables(), use.names = FALSE)
  ayuda <- paste0(
    "Usa \"todas\", una o varias de estas combinaciones: ",
    paste(names(catalogo), collapse = ", "),
    "; o tres bandas en orden rojo, verde y azul, como c(\"nir\", \"rojo\", \"verde\"). Bandas: ",
    paste(bandas, collapse = ", "), "."
  )

  if (!is.character(combinacion) || !length(combinacion) || anyNA(combinacion) ||
      any(!nzchar(trimws(combinacion)))) {
    detener("El argumento 'combinacion' debe ser texto.", ayuda)
  }

  pedido <- normalizar_texto_clave(combinacion)
  es_comb <- pedido %in% c("todas", names(catalogo))
  es_banda <- pedido %in% bandas

  desconocidos <- combinacion[!es_comb & !es_banda]
  if (length(desconocidos)) {
    detener(
      paste0("No conozco en 'combinacion': ", paste(desconocidos, collapse = ", "), "."),
      ayuda
    )
  }

  if (all(es_comb)) {
    sel <- if ("todas" %in% pedido) catalogo else catalogo[unique(pedido)]
    return(structure(sel, propia = FALSE))
  }

  if (any(es_comb)) {
    detener("En 'combinacion' mezclaste nombres de combinaciones con nombres de bandas.", ayuda)
  }
  if (length(pedido) != 3L) {
    detener(
      paste0("Para una combinaci\u00f3n propia se necesitan tres bandas y se indicaron ", length(pedido), "."),
      ayuda
    )
  }
  if (anyDuplicated(pedido)) {
    detener("Las tres bandas de una combinaci\u00f3n propia deben ser distintas.", ayuda)
  }

  igual <- vapply(catalogo, identical, logical(1), y = pedido)
  if (any(igual)) {
    return(structure(catalogo[igual], propia = FALSE))
  }
  structure(
    stats::setNames(list(pedido), paste(pedido, collapse = "_")),
    propia = TRUE
  )
}

#' Elegir la resolución y las bandas reales de una combinación en una escena
#'
#' @param bandas Tres nombres de banda en orden rojo, verde y azul.
#' @param esc Objeto `"escena"`.
#' @return Lista con `clave` (`"r10"`, `"r20"` o `"r30"`), `resolucion`,
#'   `bandas`, `tabla` (filas de `meta$bandas` en el mismo orden) y
#'   `cambio_nir` (`TRUE` si `nir` se cambió por `nir_estrecho`).
#' @noRd
bandas_de_combinacion <- function(bandas, esc) {
  cambio_nir <- FALSE
  if (identical(as.character(esc$meta$grupo[1L]), "S2")) {
    if (all(bandas %in% names(esc$refl$r10))) {
      clave <- "r10"
    } else {
      clave <- "r20"
      if (all(c("nir", "nir_estrecho") %in% bandas)) {
        detener(
          "'nir' y 'nir_estrecho' no se pueden juntar en Sentinel-2, porque 'nir' solo existe a 10 m y 'nir_estrecho' solo a 20 m.",
          "Deja una de las dos y elige otra banda."
        )
      }
      cambio_nir <- "nir" %in% bandas
      bandas[bandas == "nir"] <- "nir_estrecho"
    }
  } else {
    clave <- "r30"
    ajenas <- intersect(bandas, bandas_combinables()$solo_s2)
    if (length(ajenas)) {
      detener(
        paste0(
          "La escena ", esc$meta$escena, " es Landsat y no tiene ",
          paste(ajenas, collapse = " ni "), ": solo existe en Sentinel-2."
        ),
        "En Landsat usa azul, verde, rojo, nir, swir1 o swir2."
      )
    }
  }

  resolucion <- as.integer(sub("r", "", clave, fixed = TRUE))
  tabla <- esc$meta$bandas[esc$meta$bandas$resolucion == resolucion, , drop = FALSE]
  tabla <- tabla[match(bandas, tabla$nombre), , drop = FALSE]
  if (anyNA(tabla$nombre) || !all(bandas %in% names(esc$refl[[clave]]))) {
    detener(
      paste0("A la escena ", esc$meta$escena, " le falta alguna de estas bandas: ", paste(bandas, collapse = ", "), "."),
      "Vuelve a abrirla con leer_escenas()."
    )
  }

  list(
    clave      = clave,
    resolucion = resolucion,
    bandas     = bandas,
    tabla      = tabla,
    cambio_nir = cambio_nir
  )
}
