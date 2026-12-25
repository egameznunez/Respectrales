# Respectrales 0.0.0.9000

* Nuevas funciones `indices()` y `calcular_indices()` para consultar el catálogo de trece índices espectrales (vegetación, agua y manglares) y calcularlos por bloques con máscara de calidad por sensor, ráster `estado` con el motivo exacto de exclusión por píxel, capa `REFL_NEGATIVA`, tabla `conteo` y resumen `print()`.
* Nueva función `leer_escenas()` para abrir escenas Landsat 4–9 (Collection 2, Level-2) y Sentinel-2 Level-2A en reflectancia de superficie desde carpetas o archivos comprimidos sin cargarlas en memoria, recortarlas a una zona de estudio y exportar opcionalmente la reflectancia y las capas de calidad para QGIS.
* Nueva función `leer_poligono()` para leer, validar y reparar polígonos de zonas de estudio en formatos `.shp`, `.kml`, `.kmz` y `.gpkg` (incluyendo detección de `Undefined SRS` en versiones antiguas de GDAL), conservando huecos, polígonos múltiples y atributos en español.
* Nueva función `buscar_escenas()` para localizar y filtrar escenas Landsat 4–9 (Collection 2, Level-2) y Sentinel-2 Level-2A en carpetas descomprimidas, `.tar`, `.tar.gz`/`.tgz` y `.zip`, leyendo solo sus metadatos.
* Estructura inicial del paquete, ayuda general en español, funciones internas de mensajes, pruebas unitarias base e integración continua en Windows y Ubuntu.
