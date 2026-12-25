# Ficha 06: `citar_datos()`

**Rama:** `funcion/citar-datos`, creada a partir de `main`.
**Programada por:** Claude, a petición de Emmanuel (25 de diciembre de 2026).
**Requiere:** ficha 05 unida a `main`.
**Lógica de origen:** `cita_datos_landsat()` y `cita_datos_sentinel2()` en `referencia/comun_eo_linux.R`, y el bloque `lineas_cita` de los scripts de índices, que escribía `CITA.txt`.

## Para qué sirve

Dice cómo citar las imágenes, los índices, el paquete y R, con textos listos para copiar en una tesis o en un mapa. `resultados()` escribirá ese mismo texto en `CITA.txt`.

```r
citar_datos(escenas = NULL)
```

`escenas` acepta, completo o en parte:

- `NULL`: citas de todos los productos que usa el paquete, con `AAAA` donde va el año.
- La tabla de `buscar_escenas()`.
- El resultado de `leer_escenas()`, `calcular_indices()` o `combinar_bandas()`.

Solo usa los metadatos: funciona aunque el objeto sea de otra sesión de R o las imágenes se hayan movido. No necesita internet y no escribe archivos.

## Qué devuelve

Una lista de clase `citas`:

| Elemento | Contenido |
| --- | --- |
| `datos` | Cita de cada producto usado, sin repetir |
| `atribucion` | Texto para mapas y figuras, uno por misión, con los años |
| `credito` | Una línea de crédito para el pie del mapa |
| `indices` | Referencias de los índices calculados; vacío si el objeto no tiene índices |
| `paquete` | Cita de Respectrales |
| `programas` | R y `terra`, con la versión instalada |
| `escenas` | `data.frame` con `escena`, `mision`, `fecha`, `zona` y `linea_base` |
| `texto` | Todo lo anterior por renglones; es lo que muestra `print()` y lo que irá en `CITA.txt` |

## Textos

Los DOI son los mismos de los scripts. El resto de cada cita se actualizó a la que hoy recomiendan USGS y ESA.

| Imágenes | Cita |
| --- | --- |
| Landsat 4 y 5 | Earth Resources Observation and Science (EROS) Center. (2020). Landsat 4-5 Thematic Mapper Level-2, Collection 2 [dataset]. U.S. Geological Survey. https://doi.org/10.5066/P9IAXOVV |
| Landsat 7 | Earth Resources Observation and Science (EROS) Center. (2020). Landsat 7 Enhanced Thematic Mapper Plus Level-2, Collection 2 [dataset]. U.S. Geological Survey. https://doi.org/10.5066/P9C7I13B |
| Landsat 8 y 9 | Earth Resources Observation and Science (EROS) Center. (2020). Landsat 8-9 Operational Land Imager / Thermal Infrared Sensor Level-2, Collection 2 [dataset]. U.S. Geological Survey. https://doi.org/10.5066/P9OGBGM6 |
| Sentinel-2, línea base 05.00 o posterior | Copernicus Sentinel-2 (processed by ESA), 2021, MSI Level-2A BOA Reflectance Product. Collection 1. European Space Agency. https://doi.org/10.5270/S2_-znk9xsj |
| Sentinel-2, línea base anterior o desconocida | Copernicus Sentinel-2 (processed by ESA), *años*, MSI Level-2A BOA Reflectance Product, processing baseline *02.12*. European Space Agency. |

El DOI de Sentinel-2 es de la Colección 1, que empieza en la línea base 05.00. Con líneas base anteriores se cita sin DOI y se explica por qué. La línea base sale de `meta$linea_base` o, si solo hay tabla, del nombre de la escena (`N0511` es 05.11).

- **Atribución Landsat:** `Datos Landsat 8 Collection 2 Level-2 cortesía del U.S. Geological Survey (USGS), 2025`.
- **Atribución Sentinel-2:** `Contiene datos modificados de Copernicus Sentinel-2 (2025)`.
- **Crédito:** `Datos: Landsat 8 C2 L2 SR (USGS), 2025-03-08. Proceso: Respectrales 0.1.0 (Gamez Nuñez, 2026).` Con varias misiones, separadas por punto y coma. Con más de tres fechas de una misión, la primera, la última y cuántas imágenes son.
- **Paquete:** autor sin institución, año, título, versión y dirección de GitHub. El año es un valor fijo que se cambia con cada versión publicada.
- **Índices:** la columna `referencia` de `catalogo_indices()`, sin escribirla otra vez.

## Errores

- Una ruta de archivo o cualquier otro objeto: explica qué acepta.
- Tabla vacía, tabla sin las columnas necesarias o metadatos incompletos: pide volver a usar `buscar_escenas()` o `leer_escenas()`.
- Escenas repetidas: se cuentan una vez.

## Qué no hace

No guarda archivos, no consulta internet, no da formato APA automático ni BibTeX y no cita la armonización: eso lo agregará `procesar_multitemp()`. El archivo `inst/CITATION` se hará al publicar la v0.1, con el ORCID.

## Está listo cuando

- [ ] Cada misión da su DOI, y Landsat 4 con 5 y 8 con 9 no repiten la cita.
- [ ] Sentinel-2 02.12 sale sin DOI y 05.11 con DOI.
- [ ] El mismo grupo de escenas da las mismas citas desde la tabla, las escenas y las composiciones.
- [ ] Funciona con un objeto guardado con `saveRDS()` y leído en otra sesión.
- [ ] Ningún texto nombra una institución del autor.
- [ ] `check()` con 0 errores y 0 advertencias en Windows y Ubuntu.
