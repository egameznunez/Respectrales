#' Consultar el catálogo de índices espectrales disponibles
#'
#' Devuelve una tabla descriptiva en español con los índices espectrales que
#' calcula `Respectrales`, sus fórmulas, las bandas que emplean en Sentinel-2,
#' si están disponibles para Landsat, para qué sirven, sus precauciones de uso
#' y su referencia científica original.
#'
#' **¿Qué es un índice espectral y cómo elegirlo?** Un índice espectral combina
#' la reflectancia de dos o más bandas para resaltar un rasgo de la superficie
#' (vigor de las plantas, humedad del follaje, presencia de agua superficial o
#' manglares). Ten presente que un índice es un **indicador relativo**, no una
#' medición física directa en unidades de laboratorio (por ejemplo, `NDTI` y
#' `NDCI` permiten comparar turbidez o clorofila relativa entre zonas o fechas,
#' pero no miden NTU ni concentración en mg/m³; `NDMI` refleja el agua en el
#' follaje, no la humedad del suelo).
#'
#' - **Vegetación (`"vegetacion"`):** `NDVI` es el punto de partida general;
#'   usa `SAVI` si hay poca cobertura vegetal y mucho suelo visible, `EVI` o
#'   `GNDVI` en vegetación muy densa donde `NDVI` se satura, `NDMI` para el
#'   contenido de agua de las plantas y `NDRE` (solo Sentinel-2) para clorofila
#'   en dosel desarrollado.
#' - **Agua (`"agua"`):** incluye `NDWI` y `MNDWI` para delimitar agua
#'   superficial (`MNDWI` separa mejor el agua en zonas urbanas), `NDTI`,
#'   `NDCI` (solo Sentinel-2) y `FAI` para analizar turbidez relativa,
#'   clorofila y vegetación o algas flotantes. Al pedir `"agua"` también se
#'   incluye `NDVI` como referencia de vegetación emergente o ribereña.
#' - **Manglares (`"manglares"`):** `MMRI` y `MVI` resaltan el manglar frente a
#'   otra vegetación, suelo y agua, pero **no producen un mapa de manglar por sí
#'   solos**: siempre deben revisarse con datos de campo o cartografía. Usa de
#'   preferencia imágenes tomadas en **bajamar** (en pleamar baja la exactitud,
#'   sobre todo en `MVI`) y recorta con un **polígono de la zona costera**,
#'   porque tierra adentro producen falsos positivos; además, `MVI` puede
#'   confundir palma, cultivos de riego y estanques, y el índice que mejor
#'   funciona cambia según el sitio.
#'
#' @param familia Familia de índices a consultar: `"todas"` (por defecto, los
#'   trece índices), `"vegetacion"`, `"agua"` (incluye `NDVI`) o `"manglares"`,
#'   sin distinguir mayúsculas ni acentos.
#'
#' @return Un `data.frame` con una fila por índice (en el mismo orden en que los
#'   entrega [calcular_indices()]) y nueve columnas de texto:
#'   - `indice`: sigla del índice (por ejemplo `"NDVI"`).
#'   - `nombre`: nombre descriptivo en español.
#'   - `familia`: `"vegetacion"`, `"agua"` o `"manglares"`.
#'   - `formula`: fórmula matemática en caracteres ASCII (`-`, `*`, `/`,
#'     `abs()`).
#'   - `bandas_sentinel2`: bandas y resolución nativa en Sentinel-2 (por ejemplo
#'     `"B08, B04 (10 m)"`).
#'   - `landsat`: `"si"` si puede calcularse en Landsat o `"no"` si es exclusivo
#'     de Sentinel-2 (`NDRE` y `NDCI`).
#'   - `para_que_sirve`: propósito principal del índice.
#'   - `notas`: limitaciones, supuestos y recomendaciones de interpretación.
#'   - `referencia`: cita bibliográfica y DOI del artículo original.
#'
#' @seealso [calcular_indices()] para calcular los índices sobre escenas
#'   abiertas con [leer_escenas()].
#'
#' @export
#'
#' @examples
#' # Ver los trece índices disponibles
#' tabla <- indices()
#' tabla[, c("indice", "familia", "bandas_sentinel2", "landsat")]
#'
#' # Consultar únicamente los índices de agua (incluye NDVI)
#' indices("agua")[, c("indice", "nombre", "para_que_sirve")]
#'
#' # Consultar los índices de manglares y sus notas de uso
#' indices("manglares")[, c("indice", "para_que_sirve", "notas")]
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
