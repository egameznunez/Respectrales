# Ficha 05: `combinar_bandas()`

**Rama:** `funcion/combinar-bandas`, creada a partir de `origin/fichas/combinar-bandas`.
**Programada por:** Claude, a petición de Emmanuel (25 de diciembre de 2026).
**Requiere:** ficha 04 unida a `main`.
**Lógica de origen:** `escribir_vrt_rgb()` en `referencia/comun_eo_linux.R`. El script hacía un `.vrt` de color verdadero que dependía de las imágenes originales y del programa `gdalbuildvrt`. Aquí se guarda un GeoTIFF independiente. Las combinaciones están en el resumen, sección "Composiciones de color".

## Para qué sirve

Junta tres bandas en una imagen de color para interpretarla a simple vista en QGIS.

```r
combinar_bandas(escenas, combinacion = "todas", ocho_bits = FALSE, guardar = TRUE,
                carpeta_salida = NULL, sobrescribir = FALSE, poligono = NULL)
```

| Argumento | Acepta |
| --- | --- |
| `escenas` | Una o varias rutas, con las mismas reglas que `leer_escenas()`: escena comprimida, carpeta descomprimida, `*_MTL.txt` o carpeta con varias. También el resultado de `leer_escenas()`, completo o una parte, con las mismas reglas que `calcular_indices()` |
| `combinacion` | `"todas"`, uno o varios nombres de la tabla, o tres bandas en orden rojo, verde y azul: `c("nir", "rojo", "verde")`. Sin distinguir mayúsculas ni acentos |
| `ocho_bits` | `TRUE` guarda **además** una versión de 8 bits con el contraste ya ajustado |
| `guardar` | `TRUE` guarda en `carpeta_salida`. `FALSE` usa la carpeta temporal de R y se pierde al cerrarla |
| `carpeta_salida` | `NULL` o una carpeta. `NULL` usa la carpeta donde está cada escena, igual que `leer_escenas()` |
| `sobrescribir` | `TRUE` reemplaza los archivos que ya existan |
| `poligono` | Lo mismo que en `leer_escenas()`. Solo con una ruta; con escenas ya abiertas es un error que manda a `leer_escenas()`. Va al final para no cambiar el orden de los demás |

**Cambio del 29 de diciembre de 2026, aprobado por Emmanuel:** antes solo aceptaba escenas ya abiertas. Con una ruta llama a `leer_escenas()`; los cálculos y los archivos no cambian.

Con `guardar = FALSE`, si se indicó `carpeta_salida` o `sobrescribir = TRUE`, informa que no tienen efecto.

## Combinaciones

Una sola tabla interna, en `R/catalogo_combinaciones.R`. Se guarda el **nombre** de la banda; el código sale de `meta$bandas`, nunca de un número fijo.

| Nombre | Rojo, verde, azul | Sentinel-2 | Landsat |
| --- | --- | --- | --- |
| `color_verdadero` | rojo, verde, azul | `r10` | `r30` |
| `infrarrojo` | nir, rojo, verde | `r10` | `r30` |
| `urbano` | swir2, swir1, rojo | `r20` | `r30` |
| `vegetacion_ciudad` | swir1, nir, azul | `r20`, con `nir_estrecho` | `r30` |
| `incendios` | swir2, nir, rojo | `r20`, con `nir_estrecho` | `r30` |

**Tres bandas propias**

- Se aceptan `azul`, `verde`, `rojo`, `nir`, `swir1` y `swir2`; en Sentinel-2, también `borde_rojo` y `nir_estrecho`.
- `c("color_verdadero", "urbano", "incendios")` también tiene tres textos. Regla: si todos son combinaciones, son combinaciones; si son exactamente tres y todos son bandas, es una combinación propia. Una mezcla, dos bandas o un nombre desconocido es un error que muestra las opciones válidas.
- Las tres bandas deben ser distintas.
- Se llama con las bandas unidas: `nir_rojo_verde`. Si es igual a una de la tabla, usa el nombre de la tabla.
- Sentinel-2: si las tres están en `r10`, sale a 10 m; si alguna solo existe en `r20`, todo sale a 20 m. En ese caso `nir` se cambia por `nir_estrecho` y se informa una vez.
- `nir` y `nir_estrecho` juntas en Sentinel-2: error, porque a 20 m serían la misma banda.
- `borde_rojo` o `nir_estrecho` en Landsat: error de esa escena que explica que solo existen en Sentinel-2.

Ninguna banda se remuestrea.

## Reglas de los píxeles

- **Reflectancia sin tocar:** negativos y mayores que 1 se conservan.
- **Sin máscara de calidad ni de saturación.** Las nubes, el humo y el fuego se ven.
- Fuera del contorno del polígono: sin dato. Con `terra::rasterize(touches = FALSE)`, como en `leer_escenas()`.
- Si a un píxel le falta una de las tres bandas, queda sin dato en las tres.

## Límites de contraste: percentiles 2 y 98

Se calculan por escena, combinación y banda, con todos los píxeles válidos dentro del polígono. Sirven para el `.qml` y para los 8 bits, así que los dos se ven iguales.

Son exactos y no necesitan la imagen en memoria: se cuentan los valores originales (DN) mientras se escribe la reflectancia.

```r
dn <- round((refl - suma) / escala)          # escala y suma de meta$bandas
conteo <- conteo + tabulate(dn, 65535)       # por bloque y por banda
```

Con el conteo acumulado se obtienen los valores que pide el percentil, con la misma definición de `quantile(type = 7)`: posición `h = (n - 1) * p + 1`, interpolando entre los dos valores vecinos. Después se pasan a reflectancia. Usa `numeric` para el conteo, no `integer`. Comprobado: da lo mismo que `quantile()`, y en una Landsat 8 y una Sentinel-2 completas la recuperación del DN no tiene error.

**8 bits:** `1 + round(254 * (refl - p2) / (p98 - p2))`, limitado de 1 a 255. El 0 es sin dato.

Si una banda tiene `p2` igual a `p98`, en los 8 bits queda en 128, el `.qml` usa `p2` y `p2 + 0.0001`, y se avisa que esa banda no tiene contraste.

Si no hay ningún píxel válido, es un error de esa combinación: avisa, no deja archivos y sigue con las demás.

## Archivos

Carpeta: `<carpeta_salida>/RES_COMPOSICIONES/<AAAAMMDD>_<mision>_<zona><sufijo>/`. Misma subcarpeta que `leer_escenas()`: saca esa parte a una función interna y úsala en los dos lugares.

| Archivo | Contenido |
| --- | --- |
| `<AAAAMMDD>_<mision>_<combinacion>_<res>m.tif` | Reflectancia, `FLT4S`, sin dato −9999 |
| `<AAAAMMDD>_<mision>_<combinacion>_<res>m.qml` | Estilo de QGIS, junto al anterior y con el mismo nombre |
| `<AAAAMMDD>_<mision>_<combinacion>_<res>m_8bits.tif` | Solo con `ocho_bits = TRUE`. `INT1U`, sin dato 0 |

- Nombres de capa con banda y código, en orden rojo, verde y azul: `nir_B08`, `rojo_B04`, `verde_B03`. En Landsat, `nir_B5` (sin `SR_`).
- GeoTIFF: `COMPRESS=DEFLATE`, `ZLEVEL=1`, `TILED=YES`, `BIGTIFF=IF_SAFER`, `PHOTOMETRIC=RGB`; en `FLT4S`, también `PREDICTOR=3`; y `progress = 0`.
- **No uses `terra::RGB()` en el ráster que se escribe:** cambia los nombres de las capas a `red`, `green` y `blue`. `PHOTOMETRIC=RGB` basta para que QGIS y `terra` reconozcan los colores. Comprobado en `terra` 1.7 y 1.9.
- Archivo provisional en la misma carpeta y renombrar al final; límite de 240 caracteres; bloques de 256 filas; `on.exit()` también si se interrumpe con Esc. Amplía `escribir_geotiff_por_bloques()` en vez de copiarla, sin cambiar lo que hace `leer_escenas()`.
- La máscara del polígono va en un `tempfile()`, una por resolución, y se borra siempre.

**Si ya existe un archivo**

- `sobrescribir = FALSE`: no lo toca, tampoco su `.qml`, y avisa. Cada archivo se revisa por separado: si existe el de reflectancia y se piden ahora los 8 bits, solo se escriben los 8 bits.
- El archivo existente se incluye en el resultado solo si coincide en extensión, resolución, sistema de coordenadas y nombres de capa. Si no coincide, el aviso dice que parece de otra zona o de otras bandas y sugiere otra `carpeta_salida` o `sobrescribir = TRUE`.
- `sobrescribir = TRUE`: el anterior se reemplaza solo cuando el nuevo está completo. Si queda un `.tif.aux.xml` del anterior, se borra, porque tiene estadísticas viejas que QGIS usaría.
- Con `sobrescribir = TRUE` y sin `ocho_bits`, si queda una versión de 8 bits anterior, avisa que no se actualizó.
- Un `.qml` suelto, sin su `.tif`, tampoco se toca con `sobrescribir = FALSE`.
- Dos escenas de la misma llamada con igual fecha, misión y zona usarían los mismos nombres: la segunda es un error de esa escena.
- En Windows no se puede reemplazar un archivo abierto. En ese caso el error pide cerrarlo en QGIS, o en R si viene de un resultado anterior, y el archivo anterior queda intacto.

**Estilo `.qml`:** `rasterrenderer` de tipo `multibandcolor`, bandas 1, 2 y 3, `StretchToMinimumMaximum` con `p2` y `p98` de cada banda, y `opacity="1"`. Números con punto decimal, sin notación científica, aunque la computadora use coma. Codificación UTF-8. Los 8 bits no llevan `.qml`.

## Qué devuelve

Una lista de clase `composiciones`, siempre lista, con los nombres de las escenas. Cada elemento es una lista de clase `composiciones_escena`:

| Elemento | Contenido |
| --- | --- |
| `reflectancia` | Lista nombrada por combinación, un `SpatRaster` de tres capas en cada una |
| `ocho_bits` | Igual, o `NULL` |
| `limites` | `data.frame` con `combinacion`, `canal` (`"rojo"`, `"verde"`, `"azul"`), `banda`, `codigo`, `p2`, `p98` y `pixeles` |
| `archivos` | `data.frame` con `combinacion`, `tipo` (`"reflectancia"`, `"ocho_bits"`, `"estilo"`), `ruta` y `nuevo` (`TRUE` si se escribió en esta llamada) |
| `meta` | El de la escena |

Si una combinación no se calculó porque todos sus archivos existían, `limites` no la incluye.

Registra como S3 `print.composiciones()` y `[.composiciones`. `print()` muestra, por escena, número, fecha, misión y zona, y debajo cada combinación con su resolución. Cierra con una línea para ver la imagen, con una combinación que sí exista, y la aclaración que ya usa `print.indices_calculados()`:

```
Para ver una imagen: terra::plotRGB(res[[1]]$reflectancia$color_verdadero, stretch = "lin")
```

## Varias escenas y avance

- Se pueden mezclar sensores. Si una falla, avisa y sigue; si fallan todas, error.
- Reutiliza las revisiones de `calcular_indices()`: argumento obligatorio, escenas de otra sesión, repetidas y archivos de origen movidos. Los mensajes deben nombrar a `combinar_bandas()`: agrega el nombre de la función como argumento interno.
- Avance: `Combinando 2 de 8 (25 %): nombre` y `color_verdadero a 10 m: 30 %`, cada 10 % aproximadamente. En imágenes de menos de 4 millones de píxeles solo avisa al terminar cada una, para no llenar la consola.
- Con una Sentinel-2 sin polígono, informa que cada combinación de 10 m ocupa cerca de 1 GB y las de 20 m, cerca de una cuarta parte, y que conviene usar un polígono o pedir solo una combinación.
- Al terminar informa la carpeta una vez por escena.

## También en esta rama

1. **`leer_escenas()`** guarda en `meta$sufijo` el sufijo de la carpeta (`""`, `"_nombre"` o `"_recorte"`), que hoy se pierde. Solo agrega ese dato. Si una escena no lo trae, usa `"_recorte"` cuando hay polígono y `""` cuando no.
2. **`NEWS.md` y `README.md`:** agrega `combinar_bandas()`.

## Ayuda

Con palabras sencillas: qué resalta cada combinación y de qué color se ve la vegetación, el agua y lo construido; que sirve para interpretar a simple vista, no para medir; que los 8 bits se ajustan a cada imagen, así que **no se comparan colores entre fechas** ni se calculan índices con ellos; que una imagen con muchas nubes puede verse oscura, porque las nubes también cuentan en el contraste; y que el fuego activo puede saturar la banda `swir2`.

## Lo que no hace

No aplica máscaras, no calcula índices, no hace mosaicos, no iguala colores entre fechas y no agrega citas. No agregues argumentos para eso.

## Dependencias

Ninguna nueva.

## Pruebas

Con las escenas sintéticas que ya existen; si falta algún caso, crea el archivo en `tempfile()`.

Cuentas hechas a mano. Una banda con DN 1000, 2000, 3000, 4000 y 5000, escala 0.0001 y suma −0.1 da reflectancias 0, 0.1, 0.2, 0.3 y 0.4:

| Dato | Cuenta | Resultado |
| --- | --- | --- |
| `p2` | posición 1.08: 0 + 0.08 × 0.1 | 0.008 |
| `p98` | posición 4.92: 0.3 + 0.92 × 0.1 | 0.392 |
| 8 bits de 0 | menor que `p2` | 1 |
| 8 bits de 0.1 | 1 + round(254 × 0.092 / 0.384) = 1 + round(60.85) | 62 |
| 8 bits de 0.3 | 1 + round(254 × 0.292 / 0.384) = 1 + round(193.15) | 194 |
| 8 bits de 0.4 | mayor que `p98` | 255 |

- [ ] Las seis cuentas de la tabla.
- [ ] Las cinco combinaciones usan las bandas correctas en OLI, TM, ETM+ y Sentinel-2, comparando valores con la banda original y no solo nombres.
- [ ] Bandas propias: a 10 m, a 20 m con cambio de `nir`, igual a una de la tabla, repetidas, dos bandas, mezcla con combinaciones y `borde_rojo` en Landsat.
- [ ] Tres nombres de combinaciones no se confunden con tres bandas.
- [ ] Negativos y mayores que 1 se conservan en la reflectancia. Nube y saturación no se quitan.
- [ ] Un píxel con una banda sin dato queda sin dato en las tres, y no cuenta en los percentiles. Fuera del polígono, igual.
- [ ] Percentiles iguales a `quantile(type = 7)` con datos variados, y con un solo píxel válido.
- [ ] Banda sin contraste: avisa, 128 en 8 bits y `.qml` con límites distintos. Sin píxeles válidos: avisa y no deja archivos.
- [ ] Nombres de capa, tipo de dato, valor sin dato y colores reconocidos (`terra::has.RGB()`) en los dos `.tif`.
- [ ] El `.qml` se puede leer como XML, sus límites coinciden con `limites` y usa punto decimal con `options(OutDec = ",")`.
- [ ] `sobrescribir`: `FALSE` no cambia nada (`tools::md5sum()`), `TRUE` reemplaza `.tif` y `.qml` y borra el `.aux.xml`; reflectancia existente con 8 bits nuevos; archivo existente de otra extensión no entra al resultado.
- [ ] `guardar = FALSE`: mismos valores, nada nuevo junto a la escena.
- [ ] Si falla a la mitad, no quedan archivos provisionales ni la máscara, y el archivo anterior sigue intacto.
- [ ] Dos escenas de sensores distintos, una dañada entre dos, `todas[1]`, `todas[[1]]` y `res[1]`.
- [ ] Errores claros: sin argumento, con una ruta que no existe, `poligono` con escenas ya abiertas, con la tabla de `buscar_escenas()`, escenas de otra sesión y ruta de más de 240 caracteres.
- [ ] Espacios y acentos en `carpeta_salida`.
- [ ] `buscar_escenas()` ignora `RES_COMPOSICIONES`. Las imágenes de entrada no cambian.
- [ ] Las pruebas de `leer_escenas()` siguen pasando sin modificarlas, salvo para agregar `meta$sufijo`.

## Validación de Emmanuel

Las cinco combinaciones de una Landsat y una Sentinel-2 con los polígonos de prueba, abiertas en QGIS: que el estilo cargue solo, que los colores sean los esperados y que los 8 bits se vean igual que la reflectancia. Anotar el tiempo.
