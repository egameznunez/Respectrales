# Ficha 01: `buscar_escenas()`

**Rama:** `funcion/buscar-escenas`.
**Modelo sugerido en Antigravity:** Neon.
**Requiere:** ficha 00 terminada.
**Lógica de origen:** `referencia/comun_eo_linux.R`: `leer_mtl_lineas()`, `inspeccionar_candidato_landsat()`, `descubrir_escenas_landsat()`, `inspeccionar_candidato_s2()`, `descubrir_escenas_s2()` y las funciones `xml_*`.

## Para qué sirve

Encuentra las imágenes Landsat y Sentinel-2 de una carpeta y devuelve una tabla numerada. Solo lee metadatos: no abre bandas ni descomprime imágenes.

```r
buscar_escenas(carpeta = getwd(), sensor = "todos", fecha_inicio = NULL,
               fecha_fin = NULL, subcarpetas = TRUE)
```

| Argumento | Acepta |
| --- | --- |
| `carpeta` | Una carpeta que exista. Sin indicarla, la carpeta de trabajo de R |
| `sensor` | `"todos"`, `"landsat"` o `"sentinel2"`, sin distinguir mayúsculas |
| `fecha_inicio`, `fecha_fin` | `NULL`, una fecha o texto `"AAAA-MM-DD"`. Incluyen ambos extremos |
| `subcarpetas` | `TRUE` o `FALSE`. Con `FALSE`, revisa solo la carpeta y las escenas descomprimidas que estén directamente en ella |

## Qué reconoce

| Formato | Landsat | Sentinel-2 | Prioridad |
| --- | --- | --- | --- |
| Descomprimido | Carpeta con `*_MTL.txt` | Carpeta `.SAFE` con `MTD_MSIL2A.xml` | 1 |
| Comprimido | `.tar` | `.zip` | 2 |
| Comprimido doble | `.tar.gz`, `.tgz` | no aplica | 3 |

- Reconoce las escenas por sus metadatos, no por el nombre del archivo.
- Solo acepta Landsat Collection 2 Level-2 (L2SP, L2SR) y Sentinel-2 L2A.
- Si una escena está repetida (mismo `LANDSAT_PRODUCT_ID` o `PRODUCT_URI`), conserva la de menor número de prioridad y lo informa.
- Ignora las carpetas de resultados que empiezan con `RES_`.

## Qué devuelve

Un `data.frame` ordenado por fecha y luego por nombre de escena:

| Columna | Contenido | Ejemplo |
| --- | --- | --- |
| `n` | Número de la escena | `3` |
| `fecha` | Fecha de adquisición, clase `Date` | `2024-03-15` |
| `satelite` | Programa satelital | `"Landsat"`, `"Sentinel-2"` |
| `mision` | Satélite | `"L8"`, `"S2A"` |
| `grupo` | Grupo que se puede procesar junto | `"TM"`, `"ETM"`, `"OLI"`, `"S2"` |
| `zona` | Path/row o tesela | `"026047"`, `"T14QMG"` |
| `escena` | Identificador del producto | |
| `formato` | `"carpeta"`, `"tar"`, `"zip"` o `"tar.gz"` | |
| `ruta` | Ruta completa, con `/` | |

**El número `n` se asigna antes de filtrar por sensor y fecha.** Así, `procesar_escenas(lotes = 3)` se refiere a la misma escena aunque la tabla esté filtrada. En una tabla filtrada los números pueden saltar (1, 4, 7).

Sin escenas, devuelve la misma tabla con cero filas y un mensaje que lo explica.

## Mensajes

- Siempre: qué carpeta revisó y cuántas escenas encontró de cada satélite.
- Escena repetida: cuál se omitió y cuál se conservó.
- Archivo dañado, producto L1 o Collection 1: se omite, se avisa con el nombre del archivo y la búsqueda sigue.
- Un `.zip` o `.tar` que no es una imagen satelital se ignora sin aviso.
- Se detiene solo si la carpeta no existe, `sensor` no es válido, una fecha no se entiende o `fecha_inicio` es posterior a `fecha_fin`.

## Diferencias con el script original

1. El script se detiene ante un producto inválido; la función lo omite y avisa.
2. El script usa el programa `tar` del sistema. Aquí se usa `utils::untar()` con `tar = "internal"`, y se extrae solo el MTL a una carpeta temporal.
3. El script separa Landsat y Sentinel-2. Aquí van en una sola tabla.

## Pruebas

Con archivos sintéticos: un `*_MTL.txt` por sensor (TM, ETM+, OLI de Landsat 8 y de Landsat 9), un `MTD_MSIL2A.xml` mínimo, un `.tar`, un `.tar.gz` y un `.zip`.

- [ ] Encuentra los cinco tipos y llena bien todas las columnas.
- [ ] Landsat 4 y 5 dan `TM`; 7 da `ETM`; 8 y 9 dan `OLI`; Sentinel-2 da `S2`.
- [ ] La misma escena en carpeta, `.tar` y `.tar.gz` aparece una vez, desde la carpeta.
- [ ] `n` no cambia al filtrar por `sensor` o por fecha.
- [ ] Las fechas límite quedan incluidas.
- [ ] `subcarpetas = FALSE` no entra a niveles más profundos.
- [ ] Un `.zip` dañado y un producto L1C se omiten con aviso, y el resto se encuentra.
- [ ] Una carpeta vacía devuelve cero filas con las mismas columnas.
- [ ] Funciona con una ruta que tenga espacios y acentos.
- [ ] `carpeta` inexistente, `sensor = "modis"` y fechas invertidas dan un error claro.
- [ ] No deja archivos en la carpeta del usuario ni en la temporal.

## Validación de Emmanuel

Correr `buscar_escenas()` en una carpeta real y revisar que el número de escenas, las fechas y los satélites sean correctos.
