# Respectrales <img src="man/figures/logo.png" align="right" height="139" alt="Logo hexagonal de Respectrales" />

Paquete de R en español para calcular índices espectrales de vegetación, agua y
manglares, así como composiciones de color, a partir de imágenes **Sentinel-2 L2A**
y **Landsat 4, 5, 7, 8 y 9 (Collection 2, Level-2)**.

Está pensado para cualquier persona interesada en trabajar con imágenes
satelitales, sin necesidad de saber programar. Convierte a reflectancia desde los
metadatos de cada escena, aplica la máscara de calidad propia de cada sensor, explica cada píxel
excluido y entrega resultados listos para abrir en QGIS.

## Estado

**Versión 0.1.2**. Incluye doce funciones:

* `procesar_interactivo()` para procesar imágenes paso a paso con ventanas, sin
  escribir código: índices, combinaciones de bandas o ambos. Al final entrega la
  instrucción equivalente.
* `procesar_escenas()` para hacer todo con una sola instrucción, sobre una o
  muchas imágenes, y obtener una tabla con todas las fechas.
* `procesar_multitemp()` para comparar varias fechas de Landsat, con los índices
  de Landsat 7 ajustados hacia Landsat 8 y 9.
* `buscar_escenas()` para descubrir y filtrar escenas Landsat y Sentinel-2
  leyendo únicamente sus metadatos.
* `leer_poligono()` para validar y preparar polígonos de zonas de estudio en
  `.shp`, `.kml`, `.kmz` y `.gpkg`.
* `leer_escenas()` para abrir las bandas en reflectancia de superficie sin
  cargarlas en memoria, recortarlas al polígono y exportarlas opcionalmente a
  GeoTIFF.
* `indices()` para consultar el catálogo de trece índices de vegetación, agua y
  manglares con fórmulas, bandas, usos, notas y referencias.
* `calcular_indices()` para calcular los índices por bloques junto con el ráster
  `estado` de cada píxel excluido, la capa `REFL_NEGATIVA` y el conteo de
  píxeles por código.
* `combinar_bandas()` para crear imágenes de color en reflectancia, listas para
  QGIS, con una versión opcional de 8 bits para documentos. Acepta directamente la
  ruta de las imágenes, comprimidas o no.
* `diagnostico()` para revisar cada resultado: estadísticas por fecha y zona,
  píxeles excluidos por motivo y avisos de confianza.
* `resultados()` para guardar los mapas con sus colores para QGIS, la tabla en CSV
  y las citas.
* `citar_datos()` para citar las imágenes, los índices y el paquete.

## Instalación

Se necesita R 4.2 o posterior, en Windows o Linux. Respectrales no está en CRAN;
se instala así:

1. Descarga `Respectrales_0.1.2.tar.gz` desde
   [Releases](https://github.com/egameznunez/Respectrales/releases), sin
   descomprimirlo. Si se queda
   cargando, descarga de la misma página **Source code (tar.gz)**, que se instala
   igual.
2. Ejecuta en R, una línea a la vez. La segunda abre una ventana para elegir el
   archivo descargado:

```r
install.packages("terra")
install.packages(file.choose(), repos = NULL, type = "source")
library(Respectrales)
```

También se puede instalar directamente desde GitHub:

```r
install.packages("remotes")
remotes::install_github("egameznunez/Respectrales")
```

## Documentación

* [Guía breve](https://github.com/egameznunez/Respectrales/blob/main/documentacion/Guia_breve_Respectrales.pdf):
  instalación, primeros pasos, las doce funciones y los tiempos de cálculo.
* [Documentación completa](https://github.com/egameznunez/Respectrales/blob/main/documentacion/Respectrales_documentacion.pdf):
  fórmulas, consideraciones del cálculo, referencias y la ayuda de cada función con
  ejemplos.

## Para practicar

El paquete trae imágenes de ejemplo pequeñas e inventadas:

```r
library(Respectrales)
carpeta <- system.file("ejemplos", package = "Respectrales")
buscar_escenas(carpeta)
```

Todas las funciones están en `?Respectrales`.

## Autor

**Emmanuel Jesus Gamez Nuñez**<br>
ORCID: [0009-0003-5229-4215](https://orcid.org/0009-0003-5229-4215)

## Cómo citar

> Gamez Nuñez, E. J. (2026). Respectrales: índices espectrales y composiciones de
> color con Sentinel-2 y Landsat (versión 0.1.2) [Paquete de R]. Zenodo.
> <https://doi.org/10.5281/zenodo.25734877>

El DOI sirve para todas las versiones. `citar_datos()` entrega también las citas de
las imágenes y de los índices.

## Nota sobre el desarrollo

> Basado en scripts originales del autor. La reestructuración como paquete se realizó con asistencia de inteligencia artificial; la metodología y la validación son del autor.

## Licencia

GPL (>= 3). Consulta el archivo `LICENSE.md` para ver el texto completo.
