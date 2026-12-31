ruta_pol <- function(...) {
  testthat::test_path("fixtures", "poligonos", ...)
}

test_that("lee los cuatro formatos con la misma superficie (tolerancia 0.1 %)", {
  v_shp  <- suppressMessages(leer_poligono(ruta_pol("cuadro.shp")))
  v_gpkg <- suppressMessages(leer_poligono(ruta_pol("cuadro.gpkg")))
  v_kml  <- suppressMessages(leer_poligono(ruta_pol("cuadro.kml")))
  v_kmz  <- suppressMessages(leer_poligono(ruta_pol("cuadro.kmz")))

  for (v in list(v_shp, v_gpkg, v_kml, v_kmz)) {
    expect_s4_class(v, "SpatVector")
    expect_identical(terra::geomtype(v), "polygons")
    expect_identical(names(v), "id_unidad")
    expect_equal(nrow(v), 1)
    expect_identical(as.data.frame(v)$id_unidad, "zona_total")
  }

  areas <- c(
    shp  = sum(terra::expanse(v_shp, unit = "ha")),
    gpkg = sum(terra::expanse(v_gpkg, unit = "ha")),
    kml  = sum(terra::expanse(v_kml, unit = "ha")),
    kmz  = sum(terra::expanse(v_kmz, unit = "ha"))
  )

  ref <- areas[["shp"]]
  expect_true(all(abs(areas - ref) / ref < 0.001))
})

test_that("un cuadrado de 1000 x 1000 m en UTM da 100 ha (tolerancia 0.5 %) y muestra resumen", {
  # Cuenta hecha a mano: 1000 m * 1000 m = 1,000,000 m2 = 100.0 ha
  area_esperada <- 100

  expect_message(
    v <- leer_poligono(ruta_pol("cuadro.shp")),
    regexp = "cuadro\\.shp.*1 zona.*100\\.[0-9] ha"
  )

  area_ha <- sum(terra::expanse(v, unit = "ha"))
  expect_lt(abs(area_ha - area_esperada) / area_esperada, 0.005)
})

test_that("campo_id = NULL une todos los poligonos en una sola fila zona_total", {
  v <- suppressMessages(leer_poligono(ruta_pol("zonas_3.gpkg"), campo_id = NULL))

  expect_equal(nrow(v), 1)
  expect_identical(names(v), "id_unidad")
  expect_identical(as.data.frame(v)$id_unidad, "zona_total")
})

test_that("campo_id separa tres valores, une repetidos, limpia espacios, nombra NA y conserva acentos", {
  v3 <- suppressMessages(leer_poligono(ruta_pol("zonas_3.gpkg"), campo_id = "zona_id"))
  expect_equal(nrow(v3), 3)
  expect_identical(names(v3), "id_unidad")
  expect_setequal(as.data.frame(v3)$id_unidad, c("Norte", "Centro", "Sur"))

  v_dup <- suppressMessages(leer_poligono(ruta_pol("zonas_dup.gpkg"), campo_id = "zona_id"))
  expect_equal(nrow(v_dup), 3)
  expect_identical(names(v_dup), "id_unidad")
  expect_setequal(
    as.data.frame(v_dup)$id_unidad,
    c("Norte", "Jard\u00edn Sur", "unidad_4")
  )

  # "Norte" aparece dos veces (dos cuadros de 500 x 500 m = 25 ha cada uno -> ~50 ha)
  areas <- terra::expanse(v_dup, unit = "ha")
  names(areas) <- as.data.frame(v_dup)$id_unidad
  expect_lt(abs(areas[["Norte"]] - 50) / 50, 0.01)
  expect_lt(abs(areas[["unidad_4"]] - 25) / 25, 0.01)
})

test_that("en KML y KMZ un Placemark sin name o con name vacio queda como unidad_N con campo_id = 'name'", {
  for (archivo in c("zonas_kml.kml", "zonas_kml.kmz")) {
    v <- suppressMessages(leer_poligono(ruta_pol(archivo), campo_id = "name"))
    expect_equal(nrow(v), 3)
    expect_identical(names(v), "id_unidad")
    expect_setequal(
      as.data.frame(v)$id_unidad,
      c("Parque Norte", "unidad_2", "unidad_3")
    )
  }
})

test_that("un hueco y poligonos multiples en KML se respetan", {
  v_lleno <- suppressMessages(leer_poligono(ruta_pol("cuadro.kml")))
  v_hueco <- suppressMessages(leer_poligono(ruta_pol("hueco.kml")))

  # Cuenta hecha a mano: 1000 x 1000 m (100 ha) menos hueco 500 x 500 m (25 ha) = 75 ha
  area_lleno <- sum(terra::expanse(v_lleno, unit = "ha"))
  area_hueco <- sum(terra::expanse(v_hueco, unit = "ha"))
  expect_lt(abs(area_hueco - 75) / 75, 0.005)
  expect_lt(area_hueco, area_lleno * 0.8)

  v_multi <- suppressMessages(leer_poligono(ruta_pol("multipol.kml"), campo_id = "name"))
  expect_equal(nrow(v_multi), 1)
  expect_identical(as.data.frame(v_multi)$id_unidad, "Jard\u00edn Doble")
  expect_gt(sum(terra::expanse(v_multi, unit = "ha")), 40)
})

test_that("un poligono en forma de mono se repara con aviso", {
  expect_warning(
    v <- suppressMessages(leer_poligono(ruta_pol("mono.gpkg"))),
    regexp = "cruzan|repar"
  )

  expect_s4_class(v, "SpatVector")
  expect_identical(terra::geomtype(v), "polygons")
  expect_true(all(terra::is.valid(v)))
  expect_identical(names(v), "id_unidad")
  expect_identical(as.data.frame(v)$id_unidad, "zona_total")
  # Dos triangulos de 500 x 1000 / 2 cada uno = 50 ha en total
  expect_lt(abs(sum(terra::expanse(v, unit = "ha")) - 50) / 50, 0.01)
})

test_that("el sistema de coordenadas de salida es el del archivo", {
  v_shp  <- suppressMessages(leer_poligono(ruta_pol("cuadro.shp")))
  v_gpkg <- suppressMessages(leer_poligono(ruta_pol("cuadro.gpkg")))
  v_kml  <- suppressMessages(leer_poligono(ruta_pol("cuadro.kml")))
  v_kmz  <- suppressMessages(leer_poligono(ruta_pol("cuadro.kmz")))

  expect_identical(terra::crs(v_shp, describe = TRUE)$code, "32614")
  expect_identical(terra::crs(v_gpkg, describe = TRUE)$code, "32614")
  expect_identical(terra::crs(v_kml, describe = TRUE)$code, "4326")
  expect_identical(terra::crs(v_kmz, describe = TRUE)$code, "4326")
})

test_that("da errores claros ante archivos invalidos o faltantes", {
  # Shapefile sin .prj
  expect_error(
    leer_poligono(ruta_pol("sin_prj.shp")),
    regexp = "\\.prj"
  )

  # Shapefile sin .dbf
  expect_error(
    leer_poligono(ruta_pol("sin_dbf.shp")),
    regexp = "\\.dbf"
  )

  # GeoPackage sin CRS
  expect_error(
    leer_poligono(ruta_pol("sin_crs.gpkg")),
    regexp = "sistema de coordenadas"
  )

  # Lineas (gpkg y kml)
  expect_error(
    leer_poligono(ruta_pol("lineas.gpkg")),
    regexp = "l\u00edneas"
  )
  expect_error(
    leer_poligono(ruta_pol("lineas.kml")),
    regexp = "l\u00edneas"
  )

  # Puntos (gpkg y kml)
  expect_error(
    leer_poligono(ruta_pol("puntos.gpkg")),
    regexp = "puntos"
  )
  expect_error(
    leer_poligono(ruta_pol("puntos.kml")),
    regexp = "puntos"
  )

  # Formato no admitido (.txt)
  expect_error(
    leer_poligono(ruta_pol("texto.txt")),
    regexp = "formato|admite"
  )

  # Archivo inexistente
  expect_error(
    leer_poligono(ruta_pol("no_existe.gpkg")),
    regexp = "No encontr\u00e9"
  )

  # campo_id inexistente (muestra columnas disponibles)
  expect_error(
    leer_poligono(ruta_pol("zonas_3.gpkg"), campo_id = "col_falsa"),
    regexp = "zona_id"
  )

  # KMZ danado
  expect_error(
    leer_poligono(ruta_pol("danado.kmz")),
    regexp = "da\u00f1ado"
  )
})

test_that("GeoPackage con varias capas avisa y usa la primera de poligonos", {
  expect_warning(
    v <- suppressMessages(leer_poligono(ruta_pol("dos_capas.gpkg"))),
    regexp = "parques"
  )

  expect_equal(nrow(v), 1)
  expect_identical(names(v), "id_unidad")
  # La capa "parques" mide ~100 ha (la tercera capa "otros" mide ~400 ha)
  expect_lt(abs(sum(terra::expanse(v, unit = "ha")) - 100) / 100, 0.005)
})

test_that("funciona con espacios, acentos en la ruta y extensiones en mayusculas", {
  raiz <- tempfile("pol_rutas_")
  dir_esp <- file.path(raiz, "Proyecto \u00e1rea urbana", "pol\u00edgonos 2026")
  dir.create(dir_esp, recursive = TRUE)
  on.exit(unlink(raiz, recursive = TRUE, force = TRUE), add = TRUE)

  # GeoPackage con espacios, acentos y extension en mayusculas
  dest_gpkg <- file.path(dir_esp, "\u00e1rea de estudio.GPKG")
  file.copy(ruta_pol("zonas_dup.gpkg"), dest_gpkg)
  v_gpkg <- suppressMessages(leer_poligono(dest_gpkg, campo_id = "zona_id"))
  expect_true("Jard\u00edn Sur" %in% as.data.frame(v_gpkg)$id_unidad)

  # KMZ con espacios y acentos en la ruta y extension en mayusculas
  dest_kmz <- file.path(dir_esp, "zona bot\u00e1nica.KMZ")
  file.copy(ruta_pol("cuadro.kmz"), dest_kmz)
  v_kmz <- suppressMessages(leer_poligono(dest_kmz))
  expect_equal(nrow(v_kmz), 1)

  # Shapefile con extensiones en mayusculas
  for (ext in c("shp", "shx", "dbf", "prj")) {
    file.copy(
      ruta_pol(paste0("cuadro.", ext)),
      file.path(dir_esp, paste0("pol\u00edgono uno.", toupper(ext)))
    )
  }
  v_shp <- suppressMessages(leer_poligono(file.path(dir_esp, "pol\u00edgono uno.SHP")))
  expect_equal(nrow(v_shp), 1)
  expect_identical(terra::crs(v_shp, describe = TRUE)$code, "32614")
})

test_that("no deja archivos en la carpeta del usuario ni en la temporal", {
  dir_usuario <- tempfile("pol_usuario_")
  dir.create(dir_usuario, recursive = TRUE)
  on.exit(unlink(dir_usuario, recursive = TRUE, force = TRUE), add = TRUE)

  dest_kmz <- file.path(dir_usuario, "cuadro.kmz")
  dest_mal <- file.path(dir_usuario, "danado.kmz")
  file.copy(ruta_pol("cuadro.kmz"), dest_kmz)
  file.copy(ruta_pol("danado.kmz"), dest_mal)

  antes_usuario <- sort(list.files(dir_usuario, all.files = TRUE, recursive = TRUE))
  antes_tmp <- sort(list.files(tempdir(), pattern = "^respectrales_kmz_", full.names = TRUE))

  v <- suppressMessages(leer_poligono(dest_kmz))
  expect_equal(nrow(v), 1)
  expect_error(leer_poligono(dest_mal), regexp = "da\u00f1ado")

  despues_usuario <- sort(list.files(dir_usuario, all.files = TRUE, recursive = TRUE))
  despues_tmp <- sort(list.files(tempdir(), pattern = "^respectrales_kmz_", full.names = TRUE))

  expect_identical(despues_usuario, antes_usuario)
  expect_identical(despues_tmp, antes_tmp)
})

test_that("al reparar conserva solo poligonos si una geometria degenerada se vuelve linea", {
  kml_mix <- tempfile(fileext = ".kml")
  on.exit(unlink(kml_mix), add = TRUE)
  writeLines(paste0(
    '<?xml version="1.0" encoding="UTF-8"?>\n',
    '<kml xmlns="http://www.opengis.net/kml/2.2"><Document>\n',
    '  <Placemark><name>Valido</name><Polygon><outerBoundaryIs><LinearRing>',
    '<coordinates>-99.10,19.40,0 -99.09,19.40,0 -99.09,19.41,0 -99.10,19.41,0 -99.10,19.40,0</coordinates>',
    '</LinearRing></outerBoundaryIs></Polygon></Placemark>\n',
    '  <Placemark><name>Degenerado</name><Polygon><outerBoundaryIs><LinearRing>',
    '<coordinates>-99.08,19.40,0 -99.07,19.40,0 -99.06,19.40,0 -99.08,19.40,0</coordinates>',
    '</LinearRing></outerBoundaryIs></Polygon></Placemark>\n',
    '</Document></kml>\n'
  ), kml_mix, useBytes = TRUE)

  expect_warning(
    v <- suppressMessages(leer_poligono(kml_mix, campo_id = "name")),
    regexp = "cruzan|repar"
  )
  expect_identical(terra::geomtype(v), "polygons")
  expect_equal(nrow(v), 1)
  expect_identical(as.data.frame(v)$id_unidad, "Valido")
})

test_that("lee shapefile antiguo sin .cpg con acentos en Latin-1 en atributos y nombres de columnas", {
  expect_false(file.exists(ruta_pol("latin1.cpg")))

  v_mun <- suppressMessages(leer_poligono(ruta_pol("latin1.shp"), campo_id = "NOM_MUN"))
  expect_equal(nrow(v_mun), 2)
  expect_identical(names(v_mun), "id_unidad")
  ids_mun <- as.data.frame(v_mun)$id_unidad
  expect_true(all(validUTF8(ids_mun)))
  expect_setequal(ids_mun, c("P\u00c1NUCO", "TAMPICO"))

  v_reg <- suppressMessages(leer_poligono(ruta_pol("latin1.shp"), campo_id = "REGI\u00d3N"))
  expect_equal(nrow(v_reg), 2)
  ids_reg <- as.data.frame(v_reg)$id_unidad
  expect_true(all(validUTF8(ids_reg)))
  expect_setequal(ids_reg, c("P\u00c1NUCO", "M\u00c9XICO"))
})

test_that("vacios en columnas numericas con decimales (NaN) se nombran unidad_N", {
  v <- suppressMessages(leer_poligono(ruta_pol("decimales.gpkg"), campo_id = "valor"))
  expect_equal(nrow(v), 3)
  expect_identical(names(v), "id_unidad")
  ids <- as.data.frame(v)$id_unidad
  expect_false("NaN" %in% ids)
  expect_setequal(ids, c("1.5", "unidad_2", "2.5"))
})

test_that("lee KML guardado en Latin-1 (ISO-8859-1) con acentos correctos", {
  v <- suppressMessages(leer_poligono(ruta_pol("latin1.kml"), campo_id = "name"))
  expect_equal(nrow(v), 2)
  ids <- as.data.frame(v)$id_unidad
  expect_true(all(validUTF8(ids)))
  expect_setequal(ids, c("P\u00e1nuco", "San Jos\u00e9"))
})

test_that("KML demasiado grande (300 mil vertices) falla con mensaje claro y sin aviso PCRE", {
  kml_grande <- tempfile(fileext = ".kml")
  on.exit(unlink(kml_grande), add = TRUE)

  n <- 300000L
  ang <- seq(0, 2 * pi, length.out = n)
  coords <- paste(
    sprintf("%.6f,%.6f,0", -99.1 + 0.01 * cos(ang), 19.4 + 0.01 * sin(ang)),
    collapse = " "
  )
  writeLines(paste0(
    '<?xml version="1.0" encoding="UTF-8"?>\n',
    '<kml xmlns="http://www.opengis.net/kml/2.2"><Document><Placemark>',
    "<name>Grande</name><Polygon><outerBoundaryIs><LinearRing><coordinates>",
    coords,
    "</coordinates></LinearRing></outerBoundaryIs></Polygon></Placemark></Document></kml>\n"
  ), kml_grande, useBytes = TRUE)

  expect_no_warning(
    expect_error(
      leer_poligono(kml_grande),
      regexp = "demasiado grande.*GeoPackage"
    )
  )
})

test_that("shapefile cortado (.shp incompleto) falla diciendo que esta danado o incompleto", {
  expect_no_warning(
    expect_error(
      leer_poligono(ruta_pol("cortado.shp")),
      regexp = "da\u00f1ado o incompleto"
    )
  )
})

test_that("nombres de KML convierten entidades XML y conservan literales dentro de CDATA", {
  v <- suppressMessages(leer_poligono(ruta_pol("entidades.kml"), campo_id = "name"))
  expect_equal(nrow(v), 3)
  ids <- as.data.frame(v)$id_unidad
  expect_setequal(
    ids,
    c(
      "Uno & dos",
      "<A> \"B\" 'C' &lt;",
      "Dentro &amp; &lt;CDATA&gt;"
    )
  )
})

test_that("leer_poligono() sin argumento obligatorio muestra las 4 lineas de ayuda en espanol", {
  cond <- tryCatch(
    leer_poligono(),
    error = function(e) e
  )

  expect_s3_class(cond, "error")
  expect_null(conditionCall(cond))

  lineas <- strsplit(conditionMessage(cond), "\n", fixed = TRUE)[[1L]]
  expect_length(lineas, 4L)
  expect_match(lineas[1L], "archivo")
  expect_identical(
    lineas[2L],
    "Estructura: leer_poligono(archivo, campo_id = NULL)"
  )
  expect_match(lineas[3L], "^Ejemplo: leer_poligono\\(")
  expect_identical(lineas[4L], "Para ver la ayuda completa: ?leer_poligono")

  # Tambien cuando solo se pasa campo_id
  cond2 <- tryCatch(
    leer_poligono(campo_id = "name"),
    error = function(e) e
  )
  expect_identical(conditionMessage(cond2), conditionMessage(cond))

  # Los demas errores (por ejemplo archivo = NULL o vacio) no cambian
  expect_error(
    leer_poligono(NULL),
    regexp = "Debes indicar la ruta de un solo archivo de pol\u00edgono"
  )
  expect_error(
    leer_poligono(""),
    regexp = "Debes indicar la ruta de un solo archivo de pol\u00edgono"
  )
})

test_that("crs_indefinido detecta textos ENGCRS Undefined SRS de GDAL 3.8 como sin sistema de coordenadas", {
  wkt_gdal38_1 <- paste0(
    'ENGCRS["Undefined SRS",EDATUM[""],CS[Cartesian,2],',
    'AXIS["(E)",east,ORDER[1],LENGTHUNIT["Meter",1]],',
    'AXIS["(N)",north,ORDER[2],LENGTHUNIT["Meter",1]]]'
  )
  wkt_gdal38_2 <- 'ENGCRS["Undefined cartesian SRS",EDATUM[""],CS[Cartesian,2]]'
  wkt_gdal38_3 <- 'GEOGCRS["Undefined geographic SRS",DATUM["unknown",ELLIPSOID["unknown",6378137,298.257223563]]]'
  wkt_local    <- 'LOCAL_CS["Undefined SRS"]'

  expect_true(crs_indefinido(NA_character_))
  expect_true(crs_indefinido(""))
  expect_true(crs_indefinido("   "))
  expect_true(crs_indefinido(wkt_gdal38_1))
  expect_true(crs_indefinido(wkt_gdal38_2))
  expect_true(crs_indefinido(wkt_gdal38_3))
  expect_true(crs_indefinido(wkt_local))

  v_utm <- suppressMessages(leer_poligono(ruta_pol("cuadro.gpkg")))
  expect_false(crs_indefinido(terra::crs(v_utm)))
  expect_false(crs_indefinido("EPSG:4326"))
})

test_that("un pol\u00edgono dentro de un comentario del KML no se suma a la zona", {
  cuadro <- paste(readLines(ruta_pol("cuadro.kml"), encoding = "UTF-8", warn = FALSE), collapse = "\n")
  uno <- regmatches(cuadro, regexpr("(?s)<Placemark.*?</Placemark>", cuadro, perl = TRUE))
  f <- tempfile(fileext = ".kml")
  on.exit(unlink(f), add = TRUE)
  writeLines(sub("</Placemark>", paste0("</Placemark>\n<!-- viejo\n", uno, "\n-->"), cuadro, fixed = TRUE), f, useBytes = TRUE)
  v <- suppressMessages(leer_poligono(f, campo_id = "name"))
  expect_equal(nrow(v), 1)
  expect_equal(terra::expanse(v), terra::expanse(suppressMessages(leer_poligono(ruta_pol("cuadro.kml")))), tolerance = 1e-9)

  expect_identical(quitar_comentarios_xml("a<!-- x --><b/><!-- y\n -->c"), "a<b/>c")
  expect_identical(quitar_comentarios_xml("a<!-- sin cerrar"), "a<!-- sin cerrar")
  expect_identical(quitar_comentarios_xml("a"), "a")
})
