# Respectrales 0.0.0.9000

* Armonización interna de índices de Landsat 7 (ETM+) hacia Landsat 8 y 9 (OLI) con los coeficientes de Jensen et al. (2026) y Roy et al. (2016), como primera parte de `procesar_multitemp()`.
* Nueva función `procesar_escenas()` que hace todo con una instrucción sobre una o muchas imágenes: busca, recorta, calcula, revisa, guarda y crea la imagen de color. Una imagen dañada no detiene a las demás, al repetir solo se hacen las que faltan, no mezcla sensores distintos y junta todas las fechas en una sola tabla.
* La tabla de `resultados()` incluye el área del polígono y los límites con los que se decidió la confianza.
* Nueva función `resultados()` que guarda en `RES_INDICES/` un mapa por índice con sus colores para QGIS, las capas de reflectancia negativa y de aerosol, la tabla de `diagnostico()` en CSV y las citas.
* Nueva función `diagnostico()` con las estadísticas de cada índice por fecha y zona, los píxeles excluidos por motivo, las estadísticas sin la orilla y avisos de confianza baja y de aerosol.
* Nueva función `citar_datos()` con las citas de las imágenes, la atribución para mapas, la línea de crédito, las referencias de los índices y la cita del paquete.
* Nueva función `combinar_bandas()` para crear imágenes de color (color verdadero, infrarrojo, urbano, vegetación y ciudad, incendios o tres bandas propias) en reflectancia, con estilo `.qml` para QGIS y una versión opcional de 8 bits. El contraste usa los percentiles 2 y 98 exactos dentro del polígono, sin cargar la imagen en memoria.
* `leer_escenas()` guarda en `meta$sufijo` el final del nombre de la carpeta de resultados.
* Nuevas funciones `indices()` y `calcular_indices()` para consultar el catálogo de trece índices espectrales (vegetación, agua y manglares) y calcularlos por bloques con máscara de calidad por sensor, ráster `estado` con el motivo exacto de exclusión por píxel, capa `REFL_NEGATIVA`, tabla `conteo` y resumen `print()`.
* Nueva función `leer_escenas()` para abrir escenas Landsat 4–9 (Collection 2, Level-2) y Sentinel-2 Level-2A en reflectancia de superficie desde carpetas o archivos comprimidos sin cargarlas en memoria, recortarlas a una zona de estudio y exportar opcionalmente la reflectancia y las capas de calidad para QGIS.
* Nueva función `leer_poligono()` para leer, validar y reparar polígonos de zonas de estudio en formatos `.shp`, `.kml`, `.kmz` y `.gpkg` (incluyendo detección de `Undefined SRS` en versiones antiguas de GDAL), conservando huecos, polígonos múltiples y atributos en español.
* Nueva función `buscar_escenas()` para localizar y filtrar escenas Landsat 4–9 (Collection 2, Level-2) y Sentinel-2 Level-2A en carpetas descomprimidas, `.tar`, `.tar.gz`/`.tgz` y `.zip`, leyendo solo sus metadatos.
* Estructura inicial del paquete, ayuda general en español, funciones internas de mensajes, pruebas unitarias base e integración continua en Windows y Ubuntu.
