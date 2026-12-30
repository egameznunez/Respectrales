# Respectrales: resumen para cualquier IA

Actualizado: 30 de diciembre de 2026. Versión 0.1.2. Estado: diseño cerrado; `buscar_escenas()`, `leer_poligono()`, `leer_escenas()`, `indices()`, `calcular_indices()`, `combinar_bandas()`, `citar_datos()`, `diagnostico()`, `resultados()`, `procesar_escenas()`, `procesar_multitemp()` y `procesar_interactivo()` listos. Las 12 funciones están programadas; las ventanas ya se probaron en Fedora y Windows. La 0.1.0 se publicó el 28 de diciembre; DOI para todas las versiones: 10.5281/zenodo.25734877. La 0.1.1, con el DOI en la cita y los dos documentos en PDF, se publicó el mismo día. Sigue publicar la 0.1.2, con las combinaciones de bandas en las ventanas y la ruta directa en `combinar_bandas()`.
Las decisiones de este archivo ya están tomadas por Emmanuel. No las cambies ni las vuelvas a discutir; si algo se contradice o falta, pregunta.

## Qué es

Paquete de R en español para calcular índices de vegetación, de agua y de manglares, y composiciones de color, con imágenes **Sentinel-2 L2A** y **Landsat 4, 5, 7, 8 y 9 (Collection 2, Level-2)**. Se instala desde GitHub, no CRAN.

- **Para quién:** cualquier persona interesada, sin necesidad de programar, primero en Windows (Emmanuel, 28 de diciembre de 2026; nació para estudiantes y tesistas, pero la presentación no lo limita a ellos). Uso principal: cambio de la vegetación urbana en el tiempo.
- **Qué lo distingue:** convierte bien a reflectancia, aplica la máscara de calidad de cada sensor, explica cada píxel excluido y deja todo listo para QGIS.
- **Origen:** scripts de R del autor. Ante la duda, manda la lógica de esos scripts.
- **Licencia:** GPL-3. **Autor:** Emmanuel Jesus Gamez Nuñez, sin institución; ORCID 0009-0003-5229-4215.
- **Logo:** hexagonal, "tres paisajes" (satélite arriba, bosque a la izquierda, lago a la derecha). Archivos en `logo/final/`; en el paquete, `logo.png` va en `man/figures/logo.png`.
- **Fuera de la v0.1:** temperatura superficial, NBR/dNBR, tendencias, Sentinel-5P.

## Las 12 funciones

```r
buscar_escenas(carpeta = getwd(), sensor = "todos", fecha_inicio = NULL, fecha_fin = NULL, subcarpetas = TRUE)
leer_escenas(escenas, poligono = NULL, guardar = FALSE, carpeta_salida = NULL)
leer_poligono(archivo, campo_id = NULL)
indices(familia = "todas")
calcular_indices(escenas, indices = "todos", nir = "B08", excluir_aerosol = FALSE,
                 excluir_sin_clasificar = FALSE, conservar_sombras = FALSE,
                 carpeta_temporal = NULL)
combinar_bandas(escenas, combinacion = "todas", ocho_bits = FALSE, guardar = TRUE,
                carpeta_salida = NULL, sobrescribir = FALSE, poligono = NULL)
diagnostico(indices, buffer_interno = 0, min_pixeles_validos = 30, min_porcentaje_valido = 50)
resultados(indices, carpeta_salida = NULL, sobrescribir = FALSE, ...)
citar_datos(escenas = NULL)
procesar_escenas(escenas = getwd(), poligono = NULL, indices = "todos", combinacion = "color_verdadero",
                 lotes = TRUE, nucleos = 1, carpeta_salida = NULL, sobrescribir = FALSE, ...)
procesar_multitemp(escenas = getwd(), poligono = NULL, indices = "todos", meses = NULL,
                   metodo = "jensen2026", armonizar_agua = FALSE, carpeta_salida = NULL,
                   sobrescribir = FALSE, ...)
procesar_interactivo()
```

- `buscar_escenas()`: tabla numerada de escenas. Quita duplicados: gana la carpeta descomprimida, luego .tar o .zip, luego .tar.gz.
- `leer_escenas()`: una o varias, desde la tabla de `buscar_escenas()` o una ruta. Abre las bandas en reflectancia sin cargarlas en memoria y devuelve una lista de clase `escenas`; detalles en `fichas/03_leer_escenas.md`. Con `guardar = TRUE` escribe la reflectancia sin máscara de nubes y la capa de calidad aparte.
- `leer_poligono()`: .shp, .kml, .kmz o .gpkg. `campo_id` separa varias zonas; vacío las une. Devuelve el polígono en su propio sistema de coordenadas, con la columna `id_unidad`; `leer_escenas()` lo reproyecta a cada escena.
- `indices` acepta `"todos"`, una familia (`"agua"`, `"vegetacion"`, `"manglares"`), un nombre (`"NDMI"`) o una lista. `"agua"` incluye NDVI. `"todos"` calcula agua y vegetación, **no manglares**: esos se piden por familia o por nombre (`"MMRI"`, `"MVI"`).
- `calcular_indices()`: devuelve una lista de clase `indices_calculados` con los índices, un ráster de estado que explica cada píxel excluido y el conteo. Los resultados son temporales hasta usar `resultados()`; detalles en `fichas/04_calcular_indices.md`. `carpeta_temporal` pone los temporales en el disco, en una carpeta `t_XXXX` que se borra al cerrar R con `q()`.
- `combinar_bandas()`: guarda un GeoTIFF de reflectancia por composición, con su `.qml`; con `ocho_bits = TRUE`, además uno de 8 bits. `escenas` acepta la ruta de una escena comprimida, de su carpeta descomprimida o de una carpeta con varias, y entonces `poligono` la recorta; también el resultado de `leer_escenas()` (Emmanuel, 29 de diciembre de 2026). Detalles en `fichas/05_combinar_bandas.md`.
- `citar_datos()`: citas de las imágenes, los índices, el paquete y los programas, desde cualquier objeto del paquete o la tabla de `buscar_escenas()`. Los textos son los que recomiendan USGS y ESA; el DOI de Sentinel-2 solo se usa desde la línea base 05.00. Detalles en `fichas/06_citar_datos.md`.
- `resultados()`: guarda .tif, .qml, .aux.xml, capa de reflectancia negativa, capa de aerosol, CSV con el diagnóstico y CITA.txt, en `RES_INDICES/<fecha>_<misión>_<zona>`. Los tres puntos son los argumentos de `diagnostico()`. Detalles en `fichas/08_resultados.md`.
- `procesar_escenas()`: hace todo y siempre guarda. Usa su carpeta de salida como `carpeta_temporal`, sin que el usuario lo pida. `lotes = TRUE` procesa todas; también acepta número, fecha o nombre de la escena. Con `lotes = FALSE` y varias escenas, muestra la lista y pide elegir. Si se mezclan sensores que no se deben comparar (TM, ETM+, OLI, Sentinel-2), se detiene antes de calcular y dice qué escribir para cada grupo. Si una falla, sigue con las demás. Omite las ya terminadas solo si lo guardado corresponde a lo pedido. Con dos o más, guarda una tabla de todas las fechas y otra de estado. Los tres puntos son opciones de `calcular_indices()`, `diagnostico()` y `combinar_bandas()`. Detalles en `fichas/09_procesar_escenas.md`.
- `procesar_multitemp()`: solo Landsat, varios años, con armonización y un CSV de todas las fechas. `meses` acepta números o nombres en español. Guarda en `RES_MULTITEMP/`, para que un mapa ajustado no se confunda con uno sin ajustar; una carpeta contiene un solo método. La tabla agrega `metodo_armonizacion`, `armonizado`, `coeficientes_armonizacion` y `nota_armonizacion`. El polígono es opcional: sin él y con zonas distintas, calcula y avisa que no se comparen. No crea imágenes de color ni tendencias. Los tres puntos son `lotes`, `nucleos`, `excluir_aerosol` y las opciones de `diagnostico()`. Detalles en `fichas/11_procesar_multitemp.md`.
- `procesar_interactivo()`: sin argumentos; ventanas para elegir carpeta, imágenes, índices y combinaciones de bandas, polígono y salida, con un resumen para confirmar. Los índices y las combinaciones van en la misma lista (Emmanuel, 30 de diciembre de 2026): las familias, todas las combinaciones, cada combinación y cada índice. Solo combinaciones: se crean las elegidas con `combinar_bandas()`, sin índices ni armonización, con cualquier mezcla de satélites. Con índices, el color verdadero se crea siempre y se agregan las elegidas. Con índices de Landsat de sensores distintos, ofrece compararlos con `procesar_multitemp()`, y las combinaciones elegidas se crean aparte. Al final muestra el comando equivalente. Si no hay ventanas, pregunta en la consola.
- Al usar `library(Respectrales)` salen tres renglones: versión, autor y año; `citation("Respectrales")`; y al final "Cargado correctamente", porque el usuario lee más lo último. No menciona las ventanas, para que no parezcan la única forma de usar el paquete. El texto de la cita está en `inst/CITATION` y en `datos_paquete_cita()`; deben ser iguales.

## Índices

| Índice | Fórmula | Sentinel-2 | Familia |
| --- | --- | --- | --- |
| NDVI | (NIR − rojo) / (NIR + rojo) | B08, B04 (10 m) | vegetación |
| GNDVI | (NIR − verde) / (NIR + verde) | B08, B03 (10 m) | vegetación |
| SAVI | 1.5 (NIR − rojo) / (NIR + rojo + 0.5) | B08, B04 (10 m) | vegetación |
| EVI | 2.5 (NIR − rojo) / (NIR + 6 rojo − 7.5 azul + 1) | B08, B04, B02 (10 m) | vegetación |
| NDMI | (NIR − SWIR1) / (NIR + SWIR1) | B8A, B11 (20 m) | vegetación |
| NDRE | (NIR − borde rojo) / (NIR + borde rojo) | B8A, B05 (20 m), solo S2 | vegetación |
| NDWI | (verde − NIR) / (verde + NIR) | B03, B08 (10 m) | agua |
| MNDWI | (verde − SWIR1) / (verde + SWIR1) | B03, B11 (20 m) | agua |
| NDTI | (rojo − verde) / (rojo + verde) | B04, B03 (10 m) | agua |
| NDCI | (borde rojo − rojo) / (borde rojo + rojo) | B05, B04 (20 m), solo S2 | agua |
| FAI | NIR − línea base entre rojo y SWIR1, según longitud de onda | B04, B8A, B11 (20 m) | agua |
| MMRI | (\|MNDWI\| − \|NDVI\|) / (\|MNDWI\| + \|NDVI\|) | B03, B11, B8A, B04 (20 m) | manglares |
| MVI | \|NIR − verde\| / \|SWIR1 − verde\| | B8A, B03, B11 (20 m) | manglares |

Bandas de Landsat (azul, verde, rojo, NIR, SWIR1, SWIR2): **TM y ETM+** 1, 2, 3, 4, 5, 7. **OLI** 2, 3, 4, 5, 6, 7. Se eligen por nombre según el sensor del MTL, nunca por número fijo.

### Índices de manglares

- **Para qué sirven:** resaltar el manglar frente a otra vegetación, suelo y agua. No hacen un mapa de manglar por sí solos: hay que revisar con datos de campo o cartografía.
- **MMRI** (Diniz et al. 2019, DOI 10.3390/rs11070808): de −1 a 1; el manglar da valores muy negativos. Hecho para series de Landsat. Sin umbral universal.
- **MVI** (Baloloy et al. 2020, DOI 10.1016/j.isprsjprs.2020.06.001): más alto, más probable manglar. Umbral publicado: 4.5 en Sentinel-2 (con B08) y 4.6 en Landsat 8; aquí es orientativo y se ajusta por sitio. No tiene límite superior, así que pocos píxeles pueden inflar la media.
- **Cálculo:** negativos a 0, como en los normalizados. En ambos, sin dato si el denominador es menor que 0.005. En Sentinel-2 siempre a 20 m con B8A, aunque se use `nir = "B08"`.
- **Notas que van en la ayuda y en `indices()`:** usar de preferencia imágenes en bajamar, porque en pleamar baja la exactitud, sobre todo la de MVI; MVI confunde palma, cultivos de riego y estanques; usar un polígono de la zona costera, porque tierra adentro dan falsos positivos; el mejor índice cambia según el sitio.
- **Aviso de aerosol en Landsat 8/9:** la regla de vegetación.

## Composiciones de color (rojo, verde, azul)

| Nombre | Sentinel-2 | OLI | TM/ETM+ |
| --- | --- | --- | --- |
| `color_verdadero` | B04, B03, B02 (10 m) | 4, 3, 2 | 3, 2, 1 |
| `infrarrojo` | B08, B04, B03 (10 m) | 5, 4, 3 | 4, 3, 2 |
| `urbano` | B12, B11, B04 (20 m) | 7, 6, 4 | 7, 5, 3 |
| `vegetacion_ciudad` | B11, B8A, B02 (20 m) | 6, 5, 2 | 5, 4, 1 |
| `incendios` | B12, B8A, B04 (20 m) | 7, 5, 4 | 7, 4, 3 |

En reflectancia, sin máscara de calidad (para no borrar humo ni fuego). Los 8 bits son opcionales, estirados entre los percentiles 2 y 98 dentro del polígono. También acepta tres bandas propias, como `c("nir", "rojo", "verde")`.

## Reglas de cálculo

- **Sin remuestrear bandas.** Cada índice sale a la resolución de sus bandas. Con `nir = "B8A"`, los de 10 m se calculan con las bandas de 20 m del producto, incluido NDTI. Solo se llevan a 10 m las máscaras, por vecino más cercano: la SCL y, con `excluir_aerosol = TRUE`, la AOT.
- **Reflectancia desde los metadatos.** Landsat: DN × MULT + ADD del MTL. Sentinel-2: (DN + BOA_ADD_OFFSET) / BOA_QUANTIFICATION_VALUE; desplazamiento 0 antes de la línea base 04.00; error si la 04.00 o posterior no lo trae.
- **Valores extremos.** DN 0: sin dato. Reflectancia mayor que 1: excluida. Negativos: se llevan a 0 en índices normalizados y SAVI; si ambas bandas son negativas, sin dato. FAI y EVI usan el valor original. Denominador mínimo 0.005. EVI fuera de [−1, 1]: sin dato.
- **Píxeles ajustados por negativos:** quedan fuera de las estadísticas; el CSV da la media con y sin ellos.
- **Máscara Landsat (QA_PIXEL):** excluye relleno, nube, nube dilatada, sombra, nieve y cirro (cirro solo OLI). Conserva agua. QA_RADSAT se revisa por las bandas de cada índice.
- **Máscara Sentinel-2 (SCL):** excluye 0, 1, 2, 3, 8, 9, 10 y 11. Conserva 4, 5, 6 y 7; la 7 se cuenta en el CSV.
- **Aerosoles:** se conservan y se exportan como capa. El CSV da media, percentil 90 y % sobre 0.3, solo como aviso. `excluir_aerosol = TRUE` los quita: aerosol alto de SR_QA_AEROSOL en Landsat 8/9, más de 0.3 en los demás.
- **Aviso de aerosol en Landsat 8/9:** una regla para agua y otra para vegetación, como en los scripts. No unificarlas.
- **Avisos de confianza:** menos de 30 píxeles válidos o menos del 50 % del polígono. Solo avisan. `buffer_interno` afecta las estadísticas, no el mapa.

## Armonización (solo Landsat)

- Landsat 7 se ajusta hacia 8 y 9, que van juntos y sin transformar. Landsat 4 y 5 se calculan, pero no se armonizan y quedan marcados.
- **Jensen et al. 2026** por defecto (DOI 10.1088/1748-9326/aec6b3); Roy et al. 2016 como opción, siempre por banda y con la regresión OLS de su tabla 2.
- La reflectancia original decide qué píxeles son válidos; la armonización solo cambia el valor del índice. Detalles en `fichas/10_armonizacion.md`.
- NDVI y EVI: polinomio sobre el índice (b0, b1, b2, b3). NDVI 0.0055, 1.2289, −0.3197, 0.0575. EVI 0.0174, 1.0812, −0.1660, 0.0271. Los valores negativos no se modifican.
- GNDVI, SAVI y NDMI: recta por banda (b0, b1), con la nota "sin validación publicada". Azul 0.0018, 0.8837; verde 0.0054, 0.9139; rojo 0.0013, 0.9387; NIR 0.0264, 0.9407; SWIR1 0.0167, 0.9271; SWIR2 0.0111, 0.9384.
- Índices de agua: no se armonizan. Emmanuel decidió dejar el ajuste como experimento, difícil de activar por accidente (25 de diciembre de 2026):
  - `armonizar_agua = FALSE` por defecto. Solo se activa con `armonizar_agua = "experimental"`.
  - `armonizar_agua = TRUE` se detiene: "El ajuste de agua es un experimento y puede borrar agua de tus mapas. No se calculó nada. Si quieres probarlo de todos modos, escribe armonizar_agua = "experimental"."
  - Con `"experimental"` calcula y avisa: "ATENCIÓN: activaste un ajuste experimental de los índices de agua de Landsat 7. Estos coeficientes no se hicieron para agua: en una imagen real, los píxeles de agua con NDWI mayor que 0 bajaron de 54 % a 10 % (de 54 % a 1 % con "roy2016"). No uses estos mapas para medir agua ni para reportar resultados. Compáralos siempre con los que no tienen ajuste. Si encuentras una forma mejor de ajustarlos, compártela en la página del proyecto."
  - En la tabla, esas filas dicen "Ajuste experimental: puede borrar agua del mapa".
- Razón: en una escena real de Landsat 7, el ajuste por banda bajó los píxeles de agua con NDWI mayor que 0 de 54 % a 10 % con Jensen y a 1 % con Roy. Por lo mismo, GNDVI, SAVI y NDMI armonizados no deben usarse sobre agua.
- Índices de manglares: no se armonizan en la v0.1 y quedan marcados así en el CSV.
- Nunca usar el polinomio por banda: falla en superficies brillantes.
- En el código van los coeficientes de precisión completa publicados en landsat-harmonization.earth.
- Sentinel-2 no se armoniza. Su cambio de enero de 2022 se corrige al leer, con el desplazamiento de los metadatos.
- `procesar_escenas()` se detiene si se mezclan sensores: TM (4 y 5), ETM+ (7), OLI (8 y 9) o Sentinel-2.

## Bases técnicas

R puro con `terra`, `roxygen2`, `testthat` y `devtools::check()`. Versiones mínimas: R 4.2 y `terra` 1.7-71 (Emmanuel, 28 de diciembre de 2026), porque con `terra` 1.7-29 fallan los polígonos. Funciona en Windows, con rutas de salida de hasta 240 caracteres. Un núcleo por defecto; en la ayuda va una tabla orientativa de tiempos y del valor de `nucleos` según la RAM libre (unos 3 GB por imagen completa), solo con mediciones en Windows. Ayuda y mensajes en español; nombres de funciones sin acentos ni ñ.

**Avance en porcentaje.** Todo lo que tarde muestra su avance, como en los scripts originales: al buscar o procesar varias imágenes, cuál va y el porcentaje (`Leyendo 3 de 15 (20 %): nombre.tar`); al leer o calcular una imagen por bloques, el porcentaje de filas, cada 10 % aproximadamente. Usa `message()`, para que `suppressMessages()` lo pueda callar.

**Documentación (Emmanuel, 28 de diciembre de 2026).** Dos documentos: i) uno completo, en LaTeX y sobrio, con redacción académica impersonal: capítulos de uso, fórmulas, consideraciones del cálculo, armonización, procedimientos experimentales, tiempos, memoria y núcleos, la ayuda de las 12 funciones con ejemplos y las referencias; se arma con `Rscript documentacion/crear.R`, a partir de `documentacion/manual.Rmd` y de la ayuda del paquete (necesita pandoc y pdflatex), y ii) una guía breve de 2 páginas como máximo, con un cuadro de las 12 funciones, para qué sirven y sus argumentos principales, y las familias de índices solo mencionadas; lo técnico va en el completo. La instalación se explica para Linux en general, sin nombrar distribuciones. Los ejemplos usan las imágenes inventadas de `inst/ejemplos/`, que se crean con `data-raw/ejemplos.R`; solo va en `\dontrun{}` lo que necesita imágenes del usuario.

**Sin pruebas estadísticas.** El paquete no incluye pruebas de hipótesis ni tendencias.

## Para una versión posterior

No programar todavía.

- **MVI por región (nota de Emmanuel, 25 de diciembre de 2026; para una versión posterior).** El umbral del MVI cambia según el lugar, así que conviene ajustarlo con puntos de calibración locales en vez de aplicar 4.5 o 4.6 (Baloloy et al. 2020) de forma rígida. Ejemplo en México: en el sistema lagunar Teacapán–Agua Brava (Marismas Nacionales), Berlanga-Robles (2024) usó Landsat 5 TM de 2005 y obtuvo en manglar valores de 0.91 a 15.7 (50 puntos; mediana 3.4, media 4.4, desviación estándar 3.5) y de 0 a 2.3 en lagunas, marismas y otras coberturas (150 puntos; mediana 0.52, media 0.8, desviación 0.53). Su umbral fue 1.8, con 92 % de exactitud global y kappa de 0.93.
  Cifras verificadas en la versión preliminar (DOI 10.21203/rs.3.rs-3783054/v1); falta compararlas con la publicada en la revista (DOI 10.1007/s13157-024-01877-6).
  El método de Otsu es otra opción para elegir el umbral, propuesta por Emmanuel; ese artículo no lo usa. En Filipinas, Otsu dio 8.6 donde el mapa usó 3.5 (DOI 10.5194/isprs-archives-XLVI-4-W6-2021-235-2021), así que también hay que revisarlo. Otros mínimos reportados: de 2.7 a 5.0 según el sitio (DOI 10.5194/isprs-archives-XLVIII-4-W6-2022-391-2023).
- **Velocidad (Emmanuel, 28 de diciembre de 2026).** Calcular los índices, sacar las estadísticas y guardar los mapas en una sola pasada, sin releer los temporales. Los mapas deben salir idénticos. Medido con una Landsat 9 completa: calcular, 43 % del tiempo; estadísticas, 25 %; guardar, 24 %; color, 7 %. Comprimir con varios núcleos no ayudó en Windows.

## Quién hace qué

Claude escribe la ficha de cada función y audita el código. Antigravity programa y corre las pruebas; desde el 25 de diciembre de 2026 Claude programa las funciones sencillas y Antigravity se reserva para la armonización, que va en dos partes: primero la armonización y después el resto de `procesar_multitemp()`. Emmanuel valida con imágenes reales y aprueba. Una función a la vez, cada una en su rama.

**Fechas estimadas:** esqueleto hasta el 3 de enero; funciones principales del 4 al 31 de enero; pausa del 1 al 15 de febrero; armonización, ventanas y beta del 16 al 28 de febrero; v1.0 en agosto de 2027.
