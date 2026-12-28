#' Catálogo interno único de índices espectrales de Respectrales
#'
#' Devuelve la definición completa de los trece índices espectrales en el orden
#' canónico de resultados: familia, bandas para Landsat y Sentinel-2, resolución
#' nativa en Sentinel-2, fórmula en ASCII, nombre en español, uso, notas y
#' referencia bibliográfica. Tanto [indices()] como [calcular_indices()]
#' consultan exclusivamente esta función para no duplicar definiciones.
#'
#' @return Lista nombrada con trece elementos (uno por índice).
#' @noRd
catalogo_indices <- function() {
  codigos_s2 <- c(
    azul         = "B02",
    verde        = "B03",
    rojo         = "B04",
    borde_rojo   = "B05",
    nir          = "B08",
    nir_estrecho = "B8A",
    swir1        = "B11"
  )

  definir <- function(indice, nombre, familia, formula, bandas_landsat,
                      bandas_s2, res_s2, para_que_sirve, notas, referencia) {
    cods <- unname(codigos_s2[bandas_s2])
    bandas_s2_txt <- paste0(paste(cods, collapse = ", "), " (", res_s2, " m)")
    list(
      indice           = indice,
      nombre           = nombre,
      familia          = familia,
      formula          = formula,
      bandas_landsat   = bandas_landsat,
      bandas_s2        = bandas_s2,
      res_s2           = as.integer(res_s2),
      bandas_sentinel2 = bandas_s2_txt,
      landsat          = if (is.null(bandas_landsat)) "no" else "si",
      para_que_sirve   = para_que_sirve,
      notas            = notas,
      referencia       = referencia
    )
  }

  notas_comunes_manglar <- paste0(
    "No hace un mapa de manglar por s\u00ed solo: revisar con datos de campo ",
    "o cartograf\u00eda. Usar de preferencia im\u00e1genes en bajamar y un ",
    "pol\u00edgono de la zona costera (tierra adentro dan falsos positivos); ",
    "el mejor \u00edndice cambia seg\u00fan el sitio. En Sentinel-2 se calcula ",
    "siempre a 20 m con B8A"
  )

  lista <- list(
    definir(
      indice         = "NDVI",
      nombre         = "\u00cdndice de vegetaci\u00f3n de diferencia normalizada",
      familia        = "vegetacion",
      formula        = "(NIR - rojo) / (NIR + rojo)",
      bandas_landsat = c("nir", "rojo"),
      bandas_s2      = c("nir", "rojo"),
      res_s2         = 10L,
      para_que_sirve = "Cantidad y vigor de la vegetaci\u00f3n",
      notas          = "Se satura en vegetaci\u00f3n densa; el suelo desnudo lo afecta cuando hay poca vegetaci\u00f3n",
      referencia     = "Rouse et al. 1974, NASA SP-351, 309-317"
    ),
    definir(
      indice         = "GNDVI",
      nombre         = "NDVI con la banda verde",
      familia        = "vegetacion",
      formula        = "(NIR - verde) / (NIR + verde)",
      bandas_landsat = c("nir", "verde"),
      bandas_s2      = c("nir", "verde"),
      res_s2         = 10L,
      para_que_sirve = "Vigor de la vegetaci\u00f3n; m\u00e1s sensible a la clorofila que NDVI",
      notas          = "Compararlo solo con otros GNDVI",
      referencia     = "Gitelson et al. 1996, DOI 10.1016/S0034-4257(96)00072-7"
    ),
    definir(
      indice         = "SAVI",
      nombre         = "\u00cdndice de vegetaci\u00f3n ajustado al suelo",
      familia        = "vegetacion",
      formula        = "1.5 * (NIR - rojo) / (NIR + rojo + 0.5)",
      bandas_landsat = c("nir", "rojo"),
      bandas_s2      = c("nir", "rojo"),
      res_s2         = 10L,
      para_que_sirve = "Vegetaci\u00f3n escasa con suelo visible",
      notas          = "Usa L = 0.5",
      referencia     = "Huete 1988, DOI 10.1016/0034-4257(88)90106-X"
    ),
    definir(
      indice         = "EVI",
      nombre         = "\u00cdndice de vegetaci\u00f3n mejorado",
      familia        = "vegetacion",
      formula        = "2.5 * (NIR - rojo) / (NIR + 6 * rojo - 7.5 * azul + 1)",
      bandas_landsat = c("nir", "rojo", "azul"),
      bandas_s2      = c("nir", "rojo", "azul"),
      res_s2         = 10L,
      para_que_sirve = "Vegetaci\u00f3n densa, donde NDVI se satura",
      notas          = "Superficies muy brillantes dan valores sin sentido; fuera de -1 a 1 queda sin dato",
      referencia     = "Huete et al. 2002, DOI 10.1016/S0034-4257(02)00096-2"
    ),
    definir(
      indice         = "NDMI",
      nombre         = "\u00cdndice de humedad de diferencia normalizada",
      familia        = "vegetacion",
      formula        = "(NIR - SWIR1) / (NIR + SWIR1)",
      bandas_landsat = c("nir", "swir1"),
      bandas_s2      = c("nir_estrecho", "swir1"),
      res_s2         = 20L,
      para_que_sirve = "Contenido de agua de la vegetaci\u00f3n",
      notas          = "No mide la humedad del suelo",
      referencia     = "Hardisky et al. 1983, Photogrammetric Engineering and Remote Sensing 49(1), 85-92"
    ),
    definir(
      indice         = "NDRE",
      nombre         = "Diferencia normalizada del borde rojo",
      familia        = "vegetacion",
      formula        = "(NIR - borde_rojo) / (NIR + borde_rojo)",
      bandas_landsat = NULL,
      bandas_s2      = c("nir_estrecho", "borde_rojo"),
      res_s2         = 20L,
      para_que_sirve = "Clorofila en vegetaci\u00f3n desarrollada",
      notas          = "Solo Sentinel-2",
      referencia     = "Gitelson y Merzlyak 1994, DOI 10.1016/S0176-1617(11)81633-0; Barnes et al. 2000"
    ),
    definir(
      indice         = "NDWI",
      nombre         = "\u00cdndice de agua de diferencia normalizada",
      familia        = "agua",
      formula        = "(verde - NIR) / (verde + NIR)",
      bandas_landsat = c("verde", "nir"),
      bandas_s2      = c("verde", "nir"),
      res_s2         = 10L,
      para_que_sirve = "Resaltar agua superficial",
      notas          = "Las zonas construidas pueden confundirse con agua",
      referencia     = "McFeeters 1996, DOI 10.1080/01431169608948714"
    ),
    definir(
      indice         = "MNDWI",
      nombre         = "NDWI modificado",
      familia        = "agua",
      formula        = "(verde - SWIR1) / (verde + SWIR1)",
      bandas_landsat = c("verde", "swir1"),
      bandas_s2      = c("verde", "swir1"),
      res_s2         = 20L,
      para_que_sirve = "Agua superficial en zonas urbanas",
      notas          = "Las sombras pueden confundirse con agua",
      referencia     = "Xu 2006, DOI 10.1080/01431160600589179"
    ),
    definir(
      indice         = "NDTI",
      nombre         = "\u00cdndice de turbidez de diferencia normalizada",
      familia        = "agua",
      formula        = "(rojo - verde) / (rojo + verde)",
      bandas_landsat = c("rojo", "verde"),
      bandas_s2      = c("rojo", "verde"),
      res_s2         = 10L,
      para_que_sirve = "Comparar turbidez relativa dentro del agua",
      notas          = "Indicador relativo: no mide turbidez en NTU",
      referencia     = "Lacaux et al. 2007, DOI 10.1016/j.rse.2006.07.012"
    ),
    definir(
      indice         = "NDCI",
      nombre         = "\u00cdndice de clorofila de diferencia normalizada",
      familia        = "agua",
      formula        = "(borde_rojo - rojo) / (borde_rojo + rojo)",
      bandas_landsat = NULL,
      bandas_s2      = c("borde_rojo", "rojo"),
      res_s2         = 20L,
      para_que_sirve = "Comparar clorofila relativa en agua turbia",
      notas          = "Solo Sentinel-2. Indicador relativo: no mide concentraci\u00f3n",
      referencia     = "Mishra y Mishra 2012, DOI 10.1016/j.rse.2011.10.016"
    ),
    definir(
      indice         = "FAI",
      nombre         = "\u00cdndice de algas flotantes",
      familia        = "agua",
      formula        = "NIR - (rojo + (SWIR1 - rojo) * (lambda_NIR - lambda_rojo) / (lambda_SWIR1 - lambda_rojo))",
      bandas_landsat = c("rojo", "nir", "swir1"),
      bandas_s2      = c("rojo", "nir_estrecho", "swir1"),
      res_s2         = 20L,
      para_que_sirve = "Vegetaci\u00f3n y algas que flotan",
      notas          = "El original usa reflectancia corregida por Rayleigh; aqu\u00ed se usa la de superficie. Nubes delgadas y brillo solar dan falsos positivos",
      referencia     = "Hu 2009, DOI 10.1016/j.rse.2009.05.012"
    ),
    definir(
      indice         = "MMRI",
      nombre         = "\u00cdndice modular de reconocimiento de manglar",
      familia        = "manglares",
      formula        = "(abs(MNDWI) - abs(NDVI)) / (abs(MNDWI) + abs(NDVI))",
      bandas_landsat = c("verde", "swir1", "nir", "rojo"),
      bandas_s2      = c("verde", "swir1", "nir_estrecho", "rojo"),
      res_s2         = 20L,
      para_que_sirve = "Resaltar el manglar frente a otra vegetaci\u00f3n, suelo y agua (de -1 a 1; el manglar da valores muy negativos)",
      notas          = paste0(
        "Hecho para series de Landsat; sin umbral universal. ",
        notas_comunes_manglar
      ),
      referencia     = "Diniz et al. 2019, DOI 10.3390/rs11070808"
    ),
    definir(
      indice         = "MVI",
      nombre         = "\u00cdndice de vegetaci\u00f3n de manglar",
      familia        = "manglares",
      formula        = "abs(NIR - verde) / abs(SWIR1 - verde)",
      bandas_landsat = c("nir", "verde", "swir1"),
      bandas_s2      = c("nir_estrecho", "verde", "swir1"),
      res_s2         = 20L,
      para_que_sirve = "Resaltar el manglar frente a otra vegetaci\u00f3n, suelo y agua (valores m\u00e1s altos indican mayor probabilidad de manglar)",
      notas          = paste0(
        "En pleamar baja mucho su exactitud; confunde palma, cultivos de riego ",
        "y estanques. Sin l\u00edmite superior (pocos p\u00edxeles pueden inflar ",
        "la media); umbral publicado orientativo (se ajusta por sitio): 4.5 en ",
        "Sentinel-2 y 4.6 en Landsat 8. ",
        notas_comunes_manglar
      ),
      referencia     = "Baloloy et al. 2020, DOI 10.1016/j.isprsjprs.2020.06.001"
    )
  )

  names(lista) <- vapply(lista, `[[`, character(1), "indice")
  lista
}

#' Normalizar texto quitando acentos y pasando a minúsculas sin depender del sistema
#'
#' Usa exclusivamente [base::chartr()] con secuencias Unicode `\u`, nunca
#' `iconv(..., "ASCII//TRANSLIT")`, para producir el mismo resultado en Windows,
#' macOS y Linux.
#'
#' @param x Vector de caracteres.
#' @return Vector de caracteres en minúsculas, sin espacios extremos ni acentos.
#' @noRd
normalizar_texto_clave <- function(x) {
  tolower(
    chartr(
      "\u00e1\u00e9\u00ed\u00f3\u00fa\u00fc\u00f1\u00c1\u00c9\u00cd\u00d3\u00da\u00dc\u00d1",
      "aeiouunAEIOUUN",
      trimws(x)
    )
  )
}

#' Obtener los nombres de índices de una familia o grupo en el orden del catálogo
#'
#' `"agua"` incluye siempre `"NDVI"`. `"todos"` devuelve `"vegetacion"` y
#' `"agua"` (sin `"manglares"`). `"todas"` devuelve los trece índices.
#'
#' @param clave Clave ya normalizada con `normalizar_texto_clave()`.
#' @param cat Lista devuelta por `catalogo_indices()`.
#' @return Vector de caracteres con los nombres de los índices en orden canónico.
#' @noRd
indices_por_grupo <- function(clave, cat = catalogo_indices()) {
  familias <- vapply(cat, `[[`, character(1), "familia")
  nombres <- names(cat)

  switch(
    clave,
    todas      = nombres,
    todos      = nombres[familias %in% c("vegetacion", "agua")],
    vegetacion = nombres[familias == "vegetacion"],
    agua       = nombres[nombres == "NDVI" | familias == "agua"],
    manglares  = nombres[familias == "manglares"],
    character(0)
  )
}

#' Mapa unificado de bits para la capa `REFL_NEGATIVA`
#'
#' @return Vector entero nombrado por nombre espectral de banda.
#' @noRd
bits_negativa_bandas <- function() {
  c(
    azul         = 1L,
    verde        = 2L,
    rojo         = 4L,
    nir          = 8L,
    nir_estrecho = 8L,
    swir1        = 16L,
    borde_rojo   = 32L
  )
}

#' Códigos del ráster `estado` en orden de prioridad de evaluación
#'
#' @return Vector entero de longitud 12.
#' @noRd
codigos_estado_orden <- function() {
  c(0L, 11L, 12L, 13L, 14L, 15L, 21L, 22L, 23L, 2L, 3L, 1L)
}

#' Describir en palabras sencillas un código de exclusión de `estado`
#'
#' @param codigo Entero con el código de exclusión.
#' @return Cadena de texto en español.
#' @noRd
descripcion_codigo_exclusion <- function(codigo) {
  switch(
    as.character(codigo),
    "0"  = "p\u00edxeles fuera del pol\u00edgono",
    "11" = "p\u00edxeles sin dato en las bandas o en la capa de calidad",
    "12" = "presencia de nubes, sombras, nieve o cirros",
    "13" = "p\u00edxeles saturados o defectuosos",
    "14" = "aerosol alto",
    "15" = "p\u00edxeles sin clasificar en la capa SCL",
    "21" = "reflectancia mayor que 1",
    "22" = "denominador casi cero",
    "23" = "valores de EVI fuera del rango de -1 a 1",
    "p\u00edxeles excluidos por control de calidad"
  )
}
