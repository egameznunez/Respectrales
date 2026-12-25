# Ficha 03: `leer_escenas()`

**Rama:** `funcion/leer-escenas`, creada a partir de `origin/fichas/leer-escenas`.
**Modelo sugerido en Antigravity:** Carbon en medio.
**Requiere:** fichas 01 y 02 unidas a `main`.
**Lógica de origen:** `referencia/comun_eo_linux.R`: `abrir_escena_landsat()`, `abrir_escena_s2()`, `leer_offsets_s2()`, `longitud_central_s2()`, `inspeccionar_candidato_s2()` (cantidad y desplazamientos), `sufijo_poligono_corto()`. De `referencia/indices_agua_landsat_linux.R` y `referencia/indices_agua_sentinel2_linux.R`: el recorte con polígono y la conversión a reflectancia.

## Para qué sirve

Abre una o varias escenas, prepara sus bandas en reflectancia y las recorta a la zona de estudio. Es la entrada de `calcular_indices()` y `combinar_bandas()`.

```r
leer_escenas(escenas, poligono = NULL, guardar = FALSE, carpeta_salida = NULL)
```

| Argumento | Acepta |
| --- | --- |
| `escenas` | La tabla de `buscar_escenas()`, completa o filtrada. También texto con una o varias rutas: una carpeta (usa `buscar_escenas()` por dentro), un `.tar`, `.tar.gz`, `.tgz` o `.zip`, o un `*_MTL.txt` |
| `poligono` | `NULL`, el resultado de `leer_poligono()`, o la ruta de un archivo (llama a `leer_poligono()` y une todo en una zona) |
| `guardar` | `TRUE` o `FALSE`. Con `TRUE` escribe la reflectancia y la calidad en archivos |
| `carpeta_salida` | `NULL` o una carpeta. `NULL` usa la carpeta donde está cada escena |

## Regla principal: no cargar los píxeles

La función **abre** las bandas, no las lee. Nada se descomprime ni se copia. Los valores se leen hasta que una función los pide.

Se logra así con `terra`, en este orden, sobre cada banda original:

```r
r <- terra::rast(ruta)                       # dentro de .tar o .zip: /vsitar/{...}/ y /vsizip/{...}/
terra::NAflag(r) <- suma                     # DN 0 ya escalado (0 * escala + suma): sin dato
terra::scoff(r) <- cbind(escala, suma)       # reflectancia
terra::window(r) <- extension_del_recorte    # solo si hay polígono
```

En `terra`, el `NAflag` asignado desde R se compara **después** de aplicar `scoff()` (`DN * escala + suma`), mientras que el NoData del encabezado GDAL se aplica antes. Por eso `NAflag(r)` recibe el valor sin dato ya escalado:
- Reflectancia (DN 0 sin dato): `terra::NAflag(r) <- suma`, con el mismo valor de `suma` que recibe `scoff()`. Así DN 0 da siempre `NA` (tenga o no `NoData = 0` el encabezado del archivo, como en los `.jp2` de Sentinel-2) y los píxeles válidos cuya reflectancia es `0` (por ejemplo, DN 1000 en Sentinel-2 con desplazamiento −1000) conservan `0` en lugar de volverse `NA`.
- Opacidad atmosférica de TM y ETM+ (−9999 sin dato, escala `0.001`, suma `0`): `terra::NAflag(r) <- -9999 * 0.001`.
- AOT de Sentinel-2 (0 sin dato, suma `0`): `terra::NAflag(r) <- 0`.
- QA_PIXEL, QA_RADSAT, SR_QA_AEROSOL y SCL: sin `NAflag` ni `scoff`; solo llevan `window()`, porque sus ceros son valores reales.

Si en alguna versión futura de `terra` cambia este orden y no coincide con la cuenta a mano, detente y avisa; no lo cambies por otra solución.

## Qué devuelve

Una lista de clase `escenas`, siempre lista aunque sea una sola. Cada elemento se llama como la columna `escena` de la tabla y es una lista de clase `escena`:

| Elemento | Landsat | Sentinel-2 |
| --- | --- | --- |
| `refl` | lista con `r30` | lista con `r10` y `r20` |
| `calidad` | QA_PIXEL, valores originales | SCL de 20 m, valores originales |
| `saturacion` | QA_RADSAT, valores originales | `NULL` |
| `aerosol` | OLI: SR_QA_AEROSOL, valores originales. TM y ETM+: SR_ATMOS_OPACITY × 0.001 | AOT de 20 m / `AOT_QUANTIFICATION_VALUE` |
| `poligono` | `SpatVector` en el sistema de la escena, recortado a ella, con `id_unidad`; o `NULL` | igual |
| `meta` | ver abajo | ver abajo |

`refl` contiene `SpatRaster` con estas capas, en este orden:

| Ráster | Capas |
| --- | --- |
| `r30`, OLI | `azul` (2), `verde` (3), `rojo` (4), `nir` (5), `swir1` (6), `swir2` (7) |
| `r30`, TM y ETM+ | `azul` (1), `verde` (2), `rojo` (3), `nir` (4), `swir1` (5), `swir2` (7) |
| `r10` | `azul` (B02), `verde` (B03), `rojo` (B04), `nir` (B08) |
| `r20` | `azul` (B02), `verde` (B03), `rojo` (B04), `borde_rojo` (B05), `nir_estrecho` (B8A), `swir1` (B11), `swir2` (B12) |

Las bandas de `r20` son los archivos `_20m` del producto. No se remuestrea nada.

`meta` es una lista con: `escena`, `satelite`, `mision`, `grupo`, `fecha`, `zona`, `formato`, `ruta`, `nivel`, `linea_base` (`NA` en Landsat), `longitudes` (rojo, nir y swir1 en nm, para el FAI), `area_poligono_ha` (superficie completa del polígono; `NA` sin polígono) y `bandas`: `data.frame` con `resolucion`, `nombre`, `codigo`, `escala`, `suma` y `ruta`.

Agrega `print.escenas()`, registrado como método S3, para que al escribir el objeto en la consola salga una línea por escena con número, fecha, misión, zona y resolución, y si está recortada. Es lo único que se registra además de `leer_escenas()`.

## Reglas de lectura

**Landsat**

- Las bandas se eligen por nombre según el grupo, y su archivo se toma del MTL (`PRODUCT_CONTENTS`, `FILE_NAME_BAND_n`), nunca se adivina.
- Escala y suma: `REFLECTANCE_MULT_BAND_n` y `REFLECTANCE_ADD_BAND_n` del grupo `LEVEL2_SURFACE_REFLECTANCE_PARAMETERS`. El MTL trae las mismas claves en otro grupo, para Level-1, con otros valores: no se usan.
- Calidad: `FILE_NAME_QUALITY_L1_PIXEL`, `FILE_NAME_QUALITY_L1_RADIOMETRIC_SATURATION`, `FILE_NAME_QUALITY_L2_AEROSOL` (OLI) y `FILE_NAME_ATMOSPHERIC_OPACITY` (TM y ETM+), siempre del grupo `PRODUCT_CONTENTS`.
- Longitudes de onda por sensor: las del script.
- Landsat 7 desde el 31 de mayo de 2003: informar que las franjas sin dato por la falla del sensor se conservan y no se rellenan.

**Sentinel-2**

- Reflectancia = (DN + `BOA_ADD_OFFSET`) / `BOA_QUANTIFICATION_VALUE`. En `terra`: escala = 1 / cantidad, suma = desplazamiento / cantidad. El desplazamiento se busca por `band_id` de cada banda.
- `buscar_escenas()` no exige estos datos, así que **aquí sí se exigen**. Sin cantidad: error. Sin desplazamiento: 0 si la línea base es menor que 04.00, informándolo; error si es 04.00 o posterior.
- Longitudes de onda: del XML (B4, B8A y B11); si faltan, 665, 865 y 1610.
- Debe haber una sola carpeta dentro de `GRANULE`. Acepta `.jp2`, `.tif` y `.tiff`.

**Las dos**

- Cada banda original se revisa antes de aplicar la escala, como en el script: una capa, con sistema de coordenadas proyectado, resolución correcta, alineada con las demás, y sin escala ni suma propias. En Sentinel-2, 10 y 20 m comparten esquina y proporción 2:1.
- No se recorta ningún valor: los negativos y los mayores que 1 se quedan. Los trata `calcular_indices()`.
- No se aplica ninguna máscara de nubes ni de calidad.
- Falta una banda, la calidad o, en OLI, el aerosol: es un error de esa escena. Falta la opacidad de TM y ETM+ o el AOT: `aerosol = NULL` y se avisa.
- Si a una carpeta descomprimida le faltan bandas, el mensaje dice cuál falta y sugiere usar el `.tar` o `.zip` original, quitando la carpeta incompleta. `buscar_escenas()` prefiere la carpeta aunque esté incompleta.
- `.tar.gz` y `.tgz`: funciona, pero avisa que es mucho más lento y que conviene descomprimirlo a `.tar`.
- Reutiliza las funciones internas de `R/metadatos_landsat.R` y `R/metadatos_sentinel2.R`. No abras dos veces el mismo `.tar` para leer el MTL y para listar su contenido.

## Polígono

1. Se reproyecta al sistema de la escena con `terra::project()`.
2. Se recorta a la extensión de la escena. Si no la toca: error de esa escena. Si queda fuera más del 0.1 % de la superficie, avisa que solo se usa la parte cubierta.
3. Con varias zonas, las que quedan fuera se quitan y el aviso dice cuáles.
4. La extensión del recorte sale de `terra::crop(plantilla, terra::ext(poligono), snap = "out")`, por separado para 10, 20 y 30 m. La plantilla es un ráster vacío, `terra::rast(banda)`, para no leer píxeles.
5. Si una zona no contiene el centro de ningún píxel, avisa cuál; si ninguna lo contiene: error. Se revisa con `terra::rasterize(touches = FALSE)`.
6. El ráster queda recortado al **rectángulo** del polígono. Lo que está fuera del contorno se descarta después, al calcular o al guardar.

Un `SpatVector` sin la columna `id_unidad` se rechaza y se pide usar `leer_poligono()`.

## Varias escenas

- Se pueden mezclar sensores.
- Si una falla, avisa cuál y por qué, y sigue con las demás. Si fallan todas, error. Con una sola escena, el problema es directamente un error.
- Avance: `Abriendo 2 de 8 (25 %): nombre`.

## Con `guardar = TRUE`

Carpeta: `<carpeta_salida>/RES_REFLECTANCIA/<AAAAMMDD>_<mision>_<zona><sufijo>/`. El sufijo es el nombre del archivo del polígono, hasta 15 caracteres, como en el script; si el polígono llegó como objeto, `_recorte`; sin polígono, nada. `buscar_escenas()` ya ignora las carpetas `RES_`.

| Archivo | Contenido |
| --- | --- |
| `<AAAAMMDD>_<mision>_REFL_30m.tif`, `_REFL_10m.tif`, `_REFL_20m.tif` | Reflectancia, `FLT4S`, sin dato −9999, con los nombres de las capas |
| `<AAAAMMDD>_<mision>_QA_PIXEL_30m.tif`, `_QA_RADSAT_30m.tif` | Landsat, valores originales |
| `<AAAAMMDD>_<mision>_SCL_20m.tif` | Sentinel-2, valores originales |

- Fuera del polígono: reflectancia sin dato; QA_PIXEL 1 (relleno), QA_RADSAT 0 y SCL 0.
- Se lee y escribe por bloques de 512 filas como máximo, con avance cada 10 % aproximadamente: `Guardando 20250424_S2C_REFL_10m.tif: 30 %`.
- GeoTIFF con `COMPRESS=DEFLATE`, `TILED=YES`, `BIGTIFF=IF_SAFER` y, en los `FLT4S`, `PREDICTOR=3`.
- Se escribe con un nombre provisional en la misma carpeta de salida y se renombra al terminar, para no dejar un archivo a medias ni llenar la carpeta temporal del sistema. Si se interrumpe, `on.exit()` lo borra. Es la única excepción a la regla de usar `tempfile()`.
- **No sobrescribe.** Si un archivo ya existe, no lo toca, avisa y sugiere otra `carpeta_salida` o borrarlo.
- Antes de escribir revisa que las rutas no pasen de 240 caracteres.
- Al terminar informa la carpeta. El objeto que devuelve es el mismo que con `guardar = FALSE`.

## Dependencias

Ninguna nueva.

## Ayuda

Explica con palabras sencillas: qué es la reflectancia; que las imágenes no se cargan en memoria y por eso los archivos originales no deben moverse ni borrarse mientras se usan; que el resultado no se guarda con `saveRDS()`, sino que se vuelve a leer; y que guardar una escena Sentinel-2 completa, sin polígono, puede ocupar unos 2 GB.

## Diferencias con el script original

1. Abre siempre todas las bandas de la tabla, no solo las de un grupo de índices. Incluye SWIR2, que piden las composiciones de color.
2. La reflectancia la aplica `terra` al leer, no una cuenta dentro del ciclo. El resultado es el mismo.
3. Abre también SR_ATMOS_OPACITY y AOT, que los scripts no usaban.
4. No usa el programa externo `tar`.
5. Si falla una escena de varias, sigue con las demás.

## Pruebas

Escenas sintéticas de unos 40 × 40 píxeles, con los nombres y metadatos reales reducidos a lo necesario: una OLI, una TM, una ETM+, una Sentinel-2 con línea base 05.11 y otra 02.14. Las bandas de Sentinel-2 van en `.tif`, porque `terra` no siempre puede crear `.jp2`. Los comprimidos van ya hechos. Cada archivo pesa menos de 100 KB.

Cuentas hechas a mano:

| Caso | DN | Resultado |
| --- | --- | --- |
| Landsat | 10000 | 10000 × 0.0000275 − 0.2 = 0.075 |
| Landsat, negativo | 5000 | −0.0625, se conserva |
| Sentinel-2, 05.11 | 2000 | (2000 − 1000) / 10000 = 0.1 |
| Sentinel-2, 05.11, negativo | 900 | −0.01, se conserva |
| Sentinel-2, 02.14 | 1000 | 1000 / 10000 = 0.1 |
| Los dos | 0 | sin dato |

- [ ] Las seis cuentas de la tabla.
- [ ] Un desplazamiento distinto por banda se aplica a la banda correcta.
- [ ] Un MTL con las claves repetidas en el grupo Level-1 usa los valores de Level-2.
- [ ] En OLI, `nir` es la banda 5; en TM y ETM+, la 4. `swir2` es la 7 en los tres.
- [ ] La misma escena en carpeta, `.tar` y `.tar.gz`, o en `.SAFE` y `.zip`, da valores idénticos.
- [ ] El `SpatRaster` devuelto no está en memoria (`terra::inMemory()` es `FALSE`).
- [ ] Con polígono: la extensión es la esperada en 10, 20 y 30 m; el polígono sale en el sistema de la escena.
- [ ] Polígono fuera de la escena, parcialmente fuera, con una zona fuera de tres, y más pequeño que un píxel.
- [ ] Sin cantidad, sin desplazamiento en 05.11, banda faltante, bandas desalineadas y tabla vacía dan un error claro.
- [ ] Sin AOT ni opacidad: avisa y `aerosol` es `NULL`.
- [ ] Con dos escenas y una dañada: avisa y devuelve la buena.
- [ ] `guardar = TRUE`: los valores guardados coinciden con los leídos (tolerancia 1e-6), fuera del polígono quedan los valores de la ficha, no sobrescribe y no deja archivos provisionales.
- [ ] Funciona con espacios y acentos en las rutas, también dentro de `.tar` y `.zip`.
- [ ] Las imágenes de entrada no cambian (`tools::md5sum()`).

## Validación de Emmanuel

Abrir las ocho escenas reales, comprimidas y descomprimidas, con y sin los polígonos de prueba. Comparar unos píxeles con QGIS y con sus scripts originales. Anotar el tiempo y la memoria.
