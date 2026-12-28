#' Consultar el catálogo de índices espectrales disponibles
#'
#' Devuelve una tabla en español con los índices espectrales que calcula
#' `Respectrales`, sus fórmulas, las bandas que emplean en Sentinel-2, si están
#' disponibles para Landsat, para qué sirven, sus precauciones de uso y su referencia
#' original.
#'
#' Un índice espectral combina la reflectancia de dos o más bandas para resaltar un
#' rasgo de la superficie, como el vigor de las plantas, la humedad del follaje o la
#' presencia de agua superficial. Se trata de un indicador relativo, no de una
#' medición en unidades de laboratorio. Por ejemplo, `NDTI` y `NDCI` permiten comparar
#' turbidez o clorofila relativa entre zonas o fechas, pero no miden NTU ni
#' concentración en mg/m³. Por su parte, `NDMI` refleja el agua en el follaje, no la
#' humedad del suelo.
#'
#' @section Índices de vegetación:
#'
#' El `NDVI` es el punto de partida general. Si hay poca cobertura vegetal y mucho
#' suelo visible conviene utilizar `SAVI`; en vegetación muy densa, donde el `NDVI` se
#' satura, `EVI` o `GNDVI`. Por otra parte, `NDMI` se relaciona con el contenido de
#' agua de las plantas y `NDRE` (solo en Sentinel-2) con la clorofila en dosel
#' desarrollado.
#'
#' @section Índices de agua:
#'
#' `NDWI` y `MNDWI` se utilizan para delimitar agua superficial; `MNDWI` separa mejor
#' el agua en zonas urbanas. Adicionalmente, `NDTI`, `NDCI` (solo en Sentinel-2) y
#' `FAI` se emplean para analizar turbidez relativa, clorofila y vegetación o algas
#' flotantes. Al pedir `"agua"` también se incluye `NDVI`, como referencia de la
#' vegetación emergente o ribereña.
#'
#' @section Índices de manglares:
#'
#' `MMRI` y `MVI` resaltan el manglar frente a otra vegetación, suelo y agua. Sin
#' embargo, no producen un mapa de manglar por sí solos, por lo que deben revisarse
#' con datos de campo o cartografía. De preferencia se utilizan imágenes tomadas en
#' bajamar, debido a que en pleamar disminuye la exactitud, sobre todo en `MVI`, y se
#' recorta con un polígono de la zona costera, dado que tierra adentro se obtienen
#' falsos positivos. El `MVI` puede confundir palma, cultivos de riego y estanques, y
#' el índice que mejor funciona cambia según el sitio.
#'
#' @param familia Familia de índices que se consulta: `"todas"` (por defecto, los
#'   trece índices), `"vegetacion"`, `"agua"` (incluye `NDVI`) o `"manglares"`, sin
#'   distinguir mayúsculas ni acentos. No equivale a `indices = "todos"` de
#'   [calcular_indices()], que no incluye los manglares.
#'
#' @return Un `data.frame` con una fila por índice, en el mismo orden en que los
#'   entrega [calcular_indices()], y nueve columnas de texto:
#'   \item{indice}{Sigla del índice, por ejemplo, `"NDVI"`.}
#'   \item{nombre}{Nombre descriptivo en español.}
#'   \item{familia}{`"vegetacion"`, `"agua"` o `"manglares"`.}
#'   \item{formula}{Fórmula en caracteres ASCII (`-`, `*`, `/`, `abs()`).}
#'   \item{bandas_sentinel2}{Bandas y resolución nativa en Sentinel-2, por ejemplo,
#'   `"B08, B04 (10 m)"`.}
#'   \item{landsat}{`"si"` si puede calcularse en Landsat o `"no"` si es exclusivo de
#'   Sentinel-2 (`NDRE` y `NDCI`).}
#'   \item{para_que_sirve}{Propósito principal del índice.}
#'   \item{notas}{Limitaciones, supuestos y recomendaciones de interpretación.}
#'   \item{referencia}{Cita bibliográfica y DOI del artículo original.}
#'
#' @seealso [calcular_indices()] para calcular los índices sobre escenas abiertas con
#'   [leer_escenas()].
#'
#' @export
#'
#' @examples
#' # Ver los trece índices disponibles
#' tabla <- indices()
#' tabla[, c("indice", "familia", "bandas_sentinel2", "landsat")]
#'
#' # Consultar únicamente los índices de agua (incluye NDVI)
#' indices("agua")[, c("indice", "nombre")]
#'
#' # Uso y precauciones de un índice
#' tabla$para_que_sirve[tabla$indice == "NDTI"]
#' tabla$notas[tabla$indice == "NDTI"]
#'
#' # Referencias de los índices de manglares
#' indices("manglares")$referencia
indices <- function(familia = "todas") {
  if (!is.character(familia) || length(familia) != 1L || is.na(familia) ||
      !nzchar(trimws(familia))) {
    detener(
      "El argumento 'familia' debe ser un solo texto.",
      "Usa \"todas\", \"vegetacion\", \"agua\" o \"manglares\"."
    )
  }

  clave <- normalizar_texto_clave(familia)
  validas <- c("todas", "vegetacion", "agua", "manglares")
  if (!(clave %in% validas)) {
    detener(
      paste0("La familia \"", familia, "\" no existe."),
      "Usa \"todas\", \"vegetacion\", \"agua\" o \"manglares\"."
    )
  }

  cat_lista <- catalogo_indices()
  elegidos <- indices_por_grupo(clave, cat = cat_lista)
  items <- cat_lista[elegidos]

  extraer <- function(campo) {
    unname(vapply(items, `[[`, character(1), campo))
  }

  res <- data.frame(
    indice           = extraer("indice"),
    nombre           = extraer("nombre"),
    familia          = extraer("familia"),
    formula          = extraer("formula"),
    bandas_sentinel2 = extraer("bandas_sentinel2"),
    landsat          = extraer("landsat"),
    para_que_sirve   = extraer("para_que_sirve"),
    notas            = extraer("notas"),
    referencia       = extraer("referencia"),
    stringsAsFactors = FALSE
  )
  rownames(res) <- as.character(seq_len(nrow(res)))
  res
}
