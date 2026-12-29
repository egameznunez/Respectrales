#' Respectrales: índices espectrales y composiciones de color en español
#'
#' Calcula índices espectrales de vegetación, agua y manglares, así como
#' composiciones de color, a partir de imágenes Sentinel-2 L2A y Landsat 4, 5,
#' 7, 8 y 9 (Collection 2, Level-2).
#'
#' El paquete está dirigido a cualquier persona interesada en trabajar con
#' imágenes satelitales, sin necesidad de saber programar. Los valores digitales se convierten a
#' reflectancia a partir de los metadatos de cada escena, se aplica la máscara
#' de calidad de cada sensor, se registra el motivo de cada píxel excluido y se
#' generan archivos para QGIS.
#'
#' La ayuda de cada función se consulta con un signo de interrogación y su
#' nombre, por ejemplo, `?procesar_escenas`.
#'
#' @section I. Procesamiento completo:
#'
#' | Función | Para qué sirve |
#' |:---|:---|
#' | [procesar_interactivo()] | Procesar imágenes con ventanas, sin escribir código |
#' | [procesar_escenas()] | Procesar una o muchas imágenes con una sola instrucción |
#' | [procesar_multitemp()] | Comparar varias fechas de Landsat 7, 8 y 9 |
#'
#' @section II. Imágenes y zona de estudio:
#'
#' | Función | Para qué sirve |
#' |:---|:---|
#' | [buscar_escenas()] | Ver qué imágenes hay en una carpeta |
#' | [leer_poligono()] | Leer la zona de estudio (`.shp`, `.kml`, `.kmz` o `.gpkg`) |
#' | [leer_escenas()] | Abrir las bandas en reflectancia y recortarlas a la zona |
#'
#' @section III. Índices e imágenes de color:
#'
#' | Función | Para qué sirve |
#' |:---|:---|
#' | [indices()] | Consultar los trece índices: fórmula, bandas, usos y referencia |
#' | [calcular_indices()] | Calcular los índices, sin nubes ni sombras |
#' | [combinar_bandas()] | Crear imágenes de color verdadero, infrarrojo, urbano y otras |
#'
#' @section IV. Revisión, archivos y citas:
#'
#' | Función | Para qué sirve |
#' |:---|:---|
#' | [diagnostico()] | Estadísticas por fecha y zona, y avisos de confianza |
#' | [resultados()] | Guardar los mapas con sus colores para QGIS, la tabla y las citas |
#' | [citar_datos()] | Citar las imágenes, los índices y el paquete |
#'
#' @section Imágenes de ejemplo:
#'
#' El paquete incluye cuatro imágenes pequeñas y dos zonas de estudio para
#' practicar. Son imágenes inventadas que representan un paisaje con un bosque, un
#' pueblo y un lago que disminuye con los años, por lo que no sirven para ningún
#' análisis.
#'
#' | Archivo | Contenido |
#' |:---|:---|
#' | `LE07_..._20150305_...tar` | Landsat 7, 5 de marzo de 2015 |
#' | `LC08_..._20200310_...tar` | Landsat 8, 10 de marzo de 2020 |
#' | `LC09_..._20250308_...tar` | Landsat 9, 8 de marzo de 2025, con una nube sobre el lago |
#' | `S2B_..._20250312...zip` | Sentinel-2B, 12 de marzo de 2025 |
#' | `zonas.gpkg` | Las zonas `"lago"` y `"bosque"`, en la columna `nombre` |
#'
#' Los ejemplos de la ayuda utilizan estas imágenes, por lo que pueden copiarse y
#' ejecutarse sin cambios, o correrse con, por ejemplo,
#' `example(procesar_escenas)`.
#'
#' @examples
#' # La carpeta de las imágenes de ejemplo y lo que contiene
#' carpeta <- system.file("ejemplos", package = "Respectrales")
#' list.files(carpeta)
#' buscar_escenas(carpeta)[, 1:6]
"_PACKAGE"
