# Ficha 02: `leer_poligono()`

**Rama:** `funcion/leer-poligono`.
**Modelo sugerido en Antigravity:** Neon en alto.
**Requiere:** ficha 01 unida a `main`.
**Lógica de origen:** `referencia/comun_eo_linux.R`: `leer_poligono()`, `kml_a_matriz()` y las funciones que esta última use.

## Para qué sirve

Lee la zona de estudio, revisa que sirva, repara cruces y la devuelve lista para recortar imágenes. No necesita ninguna escena.

```r
leer_poligono(archivo, campo_id = NULL)
```

| Argumento | Acepta |
| --- | --- |
| `archivo` | Ruta a un solo archivo `.shp`, `.kml`, `.kmz` o `.gpkg`, sin distinguir mayúsculas en la extensión |
| `campo_id` | `NULL` une todos los polígonos en una sola zona. Con el nombre de una columna, devuelve una zona por cada valor distinto |

## Qué devuelve

Un `SpatVector` de polígonos de `terra`, **en el sistema de coordenadas del archivo**, con una sola columna:

| `campo_id` | `id_unidad` |
| --- | --- |
| `NULL` | `"zona_total"`, una fila |
| Una columna | El valor de la columna como texto y sin espacios a los lados. Valores repetidos se unen en una zona. Vacíos o `NA` se llaman `"unidad_1"`, `"unidad_2"`, según su posición en el archivo |

La columna se llama `id_unidad`, como en el script, porque `zona` ya significa path/row o tesela en `buscar_escenas()`.

## Reglas

- **KML y KMZ:** se leen con el lector propio del script, no con `terra::vect()`. Sistema de coordenadas `EPSG:4326`. Conserva huecos y polígonos múltiples. El campo disponible para `campo_id` es `name`.
- **KMZ:** se extrae con `utils::unzip()` a una carpeta de `tempfile()`, que se borra con `on.exit()`.
- **Shapefile:** exige `.shx`, `.dbf` y `.prj` junto al `.shp`, con la extensión en minúsculas o mayúsculas.
- **Codificación de atributos:** en shapefiles antiguos sin `.cpg` con acentos en Latin-1, los nombres de columnas y valores de `campo_id` que no sean UTF-8 válido (`validUTF8()`) se convierten de `"latin1"` a `"UTF-8"` con `iconv()`. Los textos que ya son UTF-8 válido no se tocan.
- **GeoPackage con varias capas:** usa la primera que tenga polígonos y avisa cuál usó.
- **Polígonos con cruces:** se reparan con `terra::makeValid()` y se avisa. Si la reparación deja líneas o puntos, se conservan solo los polígonos.
- **Dependencias:** ninguna nueva. `kml_a_matriz()` usa `stats::complete.cases()`; `stats` es parte de R y se declara en `Imports`.
- Nunca modifica el archivo de entrada ni escribe junto a él.

## Mensajes

- Al terminar, con `informar()`: nombre del archivo, número de zonas y superficie total en hectáreas, con un decimal. La superficie se calcula con `terra::expanse()` y es solo informativa.
- Con `avisar()`: polígono reparado, o capa elegida si había varias.
- Con `detener()`, cada uno con su solución:
  - El archivo no existe.
  - El formato no se admite.
  - Al shapefile le falta un archivo. Dice cuál.
  - No tiene sistema de coordenadas.
  - No contiene polígonos. Dice si contiene líneas o puntos.
  - `campo_id` no existe. Muestra las columnas disponibles.
  - El archivo está dañado y no se puede leer.

## Diferencias con el script original

1. No recibe el sistema de coordenadas de la escena ni reproyecta. Eso lo hará `leer_escenas()`, porque cada escena puede tener uno distinto.
2. `disolver` desaparece: `campo_id = NULL` equivale a `disolver = TRUE`.
3. Avisa si el GeoPackage tiene varias capas.
4. En KML y KMZ, un `<Placemark>` sin `<name>` o con `<name>` vacío queda como `NA` (en lugar de `"poligono_N"`), para que con `campo_id = "name"` reciba `"unidad_N"` según su posición en el archivo, igual que en los demás formatos.

## Pruebas

Archivos sintéticos menores de 100 KB en `tests/testthat/fixtures/`, con nombres cortos y sin acentos. Los `.kmz` y los shapefiles van ya hechos, no se crean durante la prueba. Las rutas con espacios y acentos se crean en una carpeta temporal.

- [ ] Lee los cuatro formatos y el mismo cuadrado da la misma superficie en todos, con tolerancia de 0.1 %.
- [ ] La superficie de un cuadrado de 1000 × 1000 m en UTM es de 100 ha, con tolerancia de 0.5 %, comparada con la cuenta hecha a mano.
- [ ] `campo_id = NULL` da una fila, `"zona_total"`.
- [ ] `campo_id` con tres valores da tres filas; un valor repetido se une; un `NA` recibe nombre.
- [ ] Un hueco en KML se respeta: la superficie lo descuenta.
- [ ] Un polígono en forma de moño se repara, con aviso.
- [ ] El sistema de coordenadas de salida es el del archivo.
- [ ] Shapefile sin `.prj`, archivo de líneas, archivo de puntos, `.txt`, archivo inexistente, `campo_id` inexistente y KMZ dañado dan un error claro.
- [ ] GeoPackage con dos capas: avisa y usa la primera de polígonos.
- [ ] Funciona con espacios y acentos en la ruta, y con acentos en los atributos.
- [ ] No deja archivos en la carpeta del usuario ni en la temporal.

## Validación de Emmanuel

Leer un polígono real en cada formato que use, ver `plot()` y comparar la superficie con la de QGIS.
