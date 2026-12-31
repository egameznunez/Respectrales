# Respectrales (siguiente versión)

* Los polígonos que están dentro de un comentario de un archivo KML ya no se suman a
  la zona de estudio.
* Si un mapa está abierto en QGIS cuando se intenta reemplazar, sus colores y sus
  metadatos tampoco cambian.

Los cálculos son los mismos que en la versión 0.1.2.

# Respectrales 0.1.2

* La lista de índices de `procesar_interactivo()` incluye las combinaciones de bandas:
  todas o cada una (color verdadero, falso color, urbano, vegetación y ciudad,
  incendios). Pueden elegirse solas, sin índices y con imágenes de cualquier
  satélite, o junto con los índices, que siguen creando la imagen de color verdadero.
* En `procesar_interactivo()` el polígono se pregunta después de los índices.
* `combinar_bandas()` acepta directamente la ruta de una escena comprimida, de su
  carpeta descomprimida o de una carpeta con varias, sin usar antes
  `leer_escenas()`. El nuevo argumento `poligono` la recorta a la zona de estudio.
  Usar el resultado de `leer_escenas()` funciona igual que antes.

Los cálculos son los mismos que en la versión 0.1.1.

# Respectrales 0.1.1

* La cita del paquete lleva el DOI de Zenodo, 10.5281/zenodo.25734877, que sirve
  para todas las versiones.
* La guía breve y la documentación completa se incluyen en PDF en la carpeta
  `documentacion/` del repositorio.

Los cálculos son los mismos que en la versión 0.1.0.

# Respectrales 0.1.0

Primera versión pública.

* El paquete pide ahora R 4.2 y `terra` 1.7-71 o posteriores. Con una versión antigua de `terra` (1.7-29) fallaban los polígonos.
* La referencia del NDMI es ahora Hardisky et al. (1983), que usa las mismas bandas que el paquete. Antes se citaba a Gao (1996), que usa otra banda. El cálculo no cambia.
* La ayuda aclara qué píxeles entran en la media, cómo se quita la orilla de la zona, el efecto de las franjas de Landsat 7 y cómo se nombran las carpetas de resultados.
* El paquete trae cuatro imágenes de ejemplo pequeñas e inventadas y dos zonas de estudio. Los ejemplos de la ayuda las usan y se pueden correr tal cual.
* `?Respectrales` muestra todas las funciones agrupadas por tema.
* La ayuda de todas las funciones tiene una redacción más breve y uniforme, con los códigos y los archivos de salida en tablas.
* La ayuda de `procesar_escenas()` dice cuánto tarda, qué computadora se necesita y qué valor de `nucleos` conviene, con tiempos medidos en Windows.
* `calcular_indices()` ordena sus archivos temporales por mapa, para no leer de más al guardarlos. Los valores son los mismos.
* Al cargar el paquete se muestra su versión, su autor, cómo citarlo y la confirmación de que cargó. `citation("Respectrales")` da la cita en español.
* En R para Windows los mensajes de avance aparecen al momento y no todos juntos al final.
* Nueva función `procesar_interactivo()` para procesar imágenes con ventanas y sin escribir código: pregunta paso a paso carpeta, imágenes, polígono, índices y dónde guardar, ofrece `procesar_multitemp()` si se mezclan sensores distintos de Landsat, funciona también en consola si no hay ventanas y muestra al final la instrucción equivalente para repetirla sin ventanas.
* Nueva función `procesar_multitemp()` para comparar varias fechas de Landsat: elige los meses, ajusta los índices de Landsat 7 hacia Landsat 8 y 9 con los coeficientes de Jensen et al. (2026) o de Roy et al. (2016), y guarda en `RES_MULTITEMP/` los mapas y una sola tabla que dice qué se ajustó, con qué números y por qué. El ajuste de los índices de agua es experimental y está apagado.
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
