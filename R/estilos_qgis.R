#' Colores de cada índice para QGIS
#'
#' Son las escalas de los scripts originales. MMRI y MVI no tenían: en ambos el
#' verde más oscuro queda del lado del manglar. El MVI llega a 16.5 porque Baloloy
#' et al. (2020) hallaron el manglar entre 4.5 y 16.5. Los cortes ayudan a ver el mapa y
#' no son umbrales de clasificación.
#'
#' @param indices Índices calculados en la escena. Si el NDVI va con índices de
#'   agua y sin otros de vegetación, usa la escala de agua.
#' @return Lista nombrada de `list(valores, colores)`.
#' @noRd
paletas_de_escena <- function(indices) {
  verdor <- list(
    c(-0.2, 0, 0.2, 0.4, 0.6, 0.85),
    c("#2166ac", "#d9d9d9", "#d8b365", "#a6d96a", "#1a9850", "#00441b")
  )
  agua <- list(c(-1, -0.3, 0, 0.3, 1), c("#8c510a", "#d8b365", "#f5f5f5", "#67a9cf", "#08306b"))
  paletas <- list(
    NDVI  = verdor,
    GNDVI = verdor,
    SAVI  = verdor,
    EVI   = verdor,
    NDMI  = list(
      c(-0.6, -0.2, 0, 0.2, 0.4, 0.7),
      c("#8c510a", "#dfc27d", "#f5f5f5", "#80cdc1", "#35978f", "#01665e")
    ),
    NDRE  = list(
      c(-0.2, 0, 0.15, 0.3, 0.5, 0.75),
      c("#2166ac", "#d9d9d9", "#fdae61", "#a6d96a", "#1a9850", "#00441b")
    ),
    NDWI  = agua,
    MNDWI = agua,
    NDTI  = list(
      c(-0.5, -0.1, 0, 0.2, 0.5),
      c("#2166ac", "#92c5de", "#ffffbf", "#dfc27d", "#8c510a")
    ),
    NDCI  = list(
      c(-0.2, 0, 0.1, 0.25, 0.5),
      c("#2c7bb6", "#abd9e9", "#ffffbf", "#fdae61", "#d7191c")
    ),
    FAI   = list(
      c(-0.02, 0, 0.02, 0.05, 0.10),
      c("#4575b4", "#e0e0e0", "#a6d96a", "#1a9850", "#00441b")
    ),
    MMRI  = list(
      c(-1, -0.6, -0.3, 0, 1),
      c("#00441b", "#1a9850", "#a6d96a", "#f5f5f5", "#8c510a")
    ),
    MVI   = list(
      c(0, 1.5, 3, 4.5, 10, 16.5),
      c("#d9d9d9", "#d8b365", "#a6d96a", "#41ab5d", "#006837", "#00261a")
    )
  )
  familia <- vapply(catalogo_indices()[indices], `[[`, character(1), "familia")
  if (any(familia == "agua") && !any(familia == "vegetacion" & indices != "NDVI")) {
    paletas$NDVI <- list(
      c(-1, -0.2, 0, 0.3, 0.8), c("#08519c", "#9ecae1", "#f7f7f7", "#a1d99b", "#006d2c")
    )
  }
  paletas
}

#' Colores de la opacidad (Landsat 4, 5 y 7) y del AOT (Sentinel-2)
#'
#' @noRd
paleta_aerosol <- function() {
  list(c(0, 0.1, 0.2, 0.3, 0.6), c("#ffffd4", "#fee391", "#fec44f", "#d95f0e", "#662506"))
}

#' Escapar los caracteres especiales de XML
#'
#' @noRd
escapar_xml <- function(x) {
  x <- gsub("&", "&amp;", as.character(x), fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  gsub("\"", "&quot;", x, fixed = TRUE)
}

#' Estilo `.qml` con una escala continua de colores
#'
#' Los valores fuera de la escala toman el color del extremo.
#'
#' @param paleta `list(valores, colores)`.
#' @noRd
lineas_qml_continuo <- function(paleta) {
  v <- vapply(paleta[[1L]], function(x) format(x, scientific = FALSE, decimal.mark = "."), character(1))
  n <- length(v)
  envolver_qml(c(
    sprintf(
      "    <rasterrenderer type=\"singlebandpseudocolor\" band=\"1\" opacity=\"1\" alphaBand=\"-1\" classificationMin=\"%s\" classificationMax=\"%s\">",
      v[1L], v[n]
    ),
    "      <rastershader>",
    sprintf(
      "        <colorrampshader colorRampType=\"INTERPOLATED\" classificationMode=\"1\" minimumValue=\"%s\" maximumValue=\"%s\" clip=\"0\">",
      v[1L], v[n]
    ),
    sprintf("          <item value=\"%s\" label=\"%s\" color=\"%s\" alpha=\"255\"/>", v, v, paleta[[2L]]),
    "        </colorrampshader>",
    "      </rastershader>",
    "    </rasterrenderer>"
  ))
}

#' Estilo `.qml` por clases
#'
#' @noRd
lineas_qml_clases <- function(valores, colores, etiquetas) {
  envolver_qml(c(
    "    <rasterrenderer type=\"paletted\" band=\"1\" opacity=\"1\" alphaBand=\"-1\">",
    "      <colorPalette>",
    sprintf(
      "        <paletteEntry value=\"%d\" color=\"%s\" alpha=\"255\" label=\"%s\"/>",
      as.integer(valores), colores, escapar_xml(etiquetas)
    ),
    "      </colorPalette>",
    "    </rasterrenderer>"
  ))
}

#' Partes comunes de un `.qml`
#'
#' @noRd
envolver_qml <- function(lineas) {
  c(
    "<!DOCTYPE qgis PUBLIC 'http://mrcc.com/qgis.dtd' 'SYSTEM'>",
    "<qgis version=\"3.28.0\" styleCategories=\"Symbology\">",
    "  <pipe>",
    lineas,
    "    <rasterresampler maxOversampling=\"2\"/>",
    "  </pipe>",
    "</qgis>"
  )
}

#' Porcentaje con una decimal, o "menos de 0.1"
#'
#' @noRd
texto_porcentaje <- function(parte, total) {
  pct <- 100 * parte / max(1, total)
  ifelse(pct > 0 & pct < 0.05, "menos de 0.1 %", paste0(formatC(pct, format = "f", digits = 1), " %"))
}

#' Estilo de REFL_NEGATIVA con las combinaciones de bandas presentes
#'
#' @param conteo Píxeles por código, de 0 a 63.
#' @noRd
lineas_qml_negativa <- function(conteo) {
  presentes <- which(conteo > 0) - 1L
  if (!length(presentes)) {
    return(lineas_qml_clases(0L, "#d9d9d9", "Sin p\u00edxeles v\u00e1lidos"))
  }
  bits <- c(azul = 1L, verde = 2L, rojo = 4L, NIR = 8L, SWIR1 = 16L, "borde rojo" = 32L)
  nombres <- vapply(presentes, function(k) {
    if (k == 0L) "Ninguna banda negativa" else paste(names(bits)[bitwAnd(k, bits) > 0L], collapse = " + ")
  }, character(1))
  colores <- c("#d9d9d9", grDevices::hcl.colors(63L, "Dynamic")[(1:63 * 26) %% 63 + 1])
  lineas_qml_clases(
    presentes, colores[presentes + 1L],
    paste0(nombres, " (", texto_porcentaje(conteo[presentes + 1L], sum(conteo)), ")")
  )
}

#' Estilo de AEROSOL_ALTO
#'
#' @noRd
lineas_qml_aerosol_alto <- function(conteo) {
  lineas_qml_clases(
    0:1, c("#e8e8e8", "#d95f0e"),
    paste0(c("Aerosol no alto (", "Aerosol alto ("), texto_porcentaje(conteo[1:2], sum(conteo)), ")")
  )
}

#' Archivo `.aux.xml` con estadísticas y metadatos
#'
#' @param estadisticas Vector con nombres de GDAL (`MINIMUM`, `MEAN`…).
#' @param metadatos Vector con nombres.
#' @noRd
lineas_aux_xml <- function(estadisticas, metadatos) {
  metadatos <- metadatos[!is.na(metadatos) & nzchar(metadatos)]
  estadisticas <- estadisticas[is.finite(estadisticas)]
  numeros <- vapply(
    estadisticas, function(x) format(x, digits = 15, scientific = FALSE, decimal.mark = "."), character(1)
  )
  c(
    "<PAMDataset>",
    "  <Metadata>",
    sprintf("    <MDI key=\"%s\">%s</MDI>", names(metadatos), escapar_xml(metadatos)),
    "  </Metadata>",
    "  <PAMRasterBand band=\"1\">",
    "    <Metadata>",
    if (length(numeros)) sprintf("      <MDI key=\"STATISTICS_%s\">%s</MDI>", names(numeros), numeros),
    "    </Metadata>",
    "  </PAMRasterBand>",
    "</PAMDataset>"
  )
}
