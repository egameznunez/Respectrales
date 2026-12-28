# Ficha 04: `indices()` y `calcular_indices()`

**Rama:** `funcion/calcular-indices`, creada a partir de `origin/fichas/calcular-indices`.
**Modelo sugerido en Antigravity:** Carbon en alto.
**Requiere:** ficha 03 unida a `main`.
**Lógica de origen:** `referencia/comun_eo_linux.R`: `CATALOGO_INDICES_EO`, `evaluar_indice_eo()`, `codigo_negativa_gen()`. De `referencia/indices_agua_landsat_linux.R` y `referencia/indices_agua_sentinel2_linux.R`: el ciclo por bloques, la máscara QA_PIXEL, la de QA_RADSAT, la SCL y su paso a 10 m. MMRI y MVI no están en los scripts: sus reglas están en el resumen y en esta ficha.

Van juntas porque usan la misma tabla interna de índices. `indices()` es la consulta; `calcular_indices()`, el cálculo.

```r
indices(familia = "todas")
calcular_indices(escenas, indices = "todos", nir = "B08", excluir_aerosol = FALSE,
                 excluir_sin_clasificar = FALSE, conservar_sombras = FALSE,
                 carpeta_temporal = NULL)
```

## Tabla interna de índices

Una sola función interna, en `R/catalogo_indices.R`, guarda todo lo que define a cada índice: familia, bandas, resolución, fórmula, uso, notas y referencia. Las dos funciones exportadas la usan. Nada de esto se repite en otra parte del código.

| Índice | Landsat (`r30`) | Sentinel-2 | Resolución S2 | Familia |
| --- | --- | --- | --- | --- |
| NDVI | nir, rojo | nir, rojo | 10 | vegetacion |
| GNDVI | nir, verde | nir, verde | 10 | vegetacion |
| SAVI | nir, rojo | nir, rojo | 10 | vegetacion |
| EVI | nir, rojo, azul | nir, rojo, azul | 10 | vegetacion |
| NDMI | nir, swir1 | nir_estrecho, swir1 | 20 | vegetacion |
| NDRE | no se puede | nir_estrecho, borde_rojo | 20 | vegetacion |
| NDWI | verde, nir | verde, nir | 10 | agua |
| MNDWI | verde, swir1 | verde, swir1 | 20 | agua |
| NDTI | rojo, verde | rojo, verde | 10 | agua |
| NDCI | no se puede | borde_rojo, rojo | 20 | agua |
| FAI | rojo, nir, swir1 | rojo, nir_estrecho, swir1 | 20 | agua |
| MMRI | verde, swir1, nir, rojo | verde, swir1, nir_estrecho, rojo | 20 | manglares |
| MVI | nir, verde, swir1 | nir_estrecho, verde, swir1 | 20 | manglares |

El orden de esta tabla es el orden de los resultados.

## `indices()`

`familia` acepta `"todas"`, `"agua"`, `"vegetacion"` o `"manglares"`, sin distinguir mayúsculas ni acentos (quitando acentos con `chartr()` y secuencias `\u`, nunca `iconv(..., "ASCII//TRANSLIT")`). `"agua"` incluye NDVI, igual que en `calcular_indices()`.

Devuelve un `data.frame` con una fila por índice y estas columnas de texto: `indice`, `nombre`, `familia` (sin acento), `formula` (solo ASCII: `-`, `*`, `/`, `abs()`), `bandas_sentinel2` (por ejemplo `"B08, B04 (10 m)"`), `landsat` (`"si"` o `"no"`), `para_que_sirve`, `notas` y `referencia`.

| Índice | Nombre | Para qué sirve | Notas |
| --- | --- | --- | --- |
| NDVI | Índice de vegetación de diferencia normalizada | Cantidad y vigor de la vegetación | Se satura en vegetación densa; el suelo desnudo lo afecta cuando hay poca vegetación |
| GNDVI | NDVI con la banda verde | Vigor de la vegetación; más sensible a la clorofila que NDVI | Compararlo solo con otros GNDVI |
| SAVI | Índice de vegetación ajustado al suelo | Vegetación escasa con suelo visible | Usa L = 0.5 |
| EVI | Índice de vegetación mejorado | Vegetación densa, donde NDVI se satura | Superficies muy brillantes dan valores sin sentido; fuera de −1 a 1 queda sin dato |
| NDMI | Índice de humedad de diferencia normalizada | Contenido de agua de la vegetación | No mide la humedad del suelo |
| NDRE | Diferencia normalizada del borde rojo | Clorofila en vegetación desarrollada | Solo Sentinel-2 |
| NDWI | Índice de agua de diferencia normalizada | Resaltar agua superficial | Las zonas construidas pueden confundirse con agua |
| MNDWI | NDWI modificado | Agua superficial en zonas urbanas | Las sombras pueden confundirse con agua |
| NDTI | Índice de turbidez de diferencia normalizada | Comparar turbidez relativa dentro del agua | Indicador relativo: no mide turbidez en NTU |
| NDCI | Índice de clorofila de diferencia normalizada | Comparar clorofila relativa en agua turbia | Solo Sentinel-2. Indicador relativo: no mide concentración |
| FAI | Índice de algas flotantes | Vegetación y algas que flotan | El original usa reflectancia corregida por Rayleigh; aquí se usa la de superficie. Nubes delgadas y brillo solar dan falsos positivos |
| MMRI | Índice modular de reconocimiento de manglar | Las del resumen, sección "Índices de manglares" | Las del resumen |
| MVI | Índice de vegetación de manglar | Las del resumen | Las del resumen |

Referencias:

- NDVI: Rouse et al. 1974, NASA SP-351, 309-317.
- GNDVI: Gitelson et al. 1996, DOI 10.1016/S0034-4257(96)00072-7.
- SAVI: Huete 1988, DOI 10.1016/0034-4257(88)90106-X.
- EVI: Huete et al. 2002, DOI 10.1016/S0034-4257(02)00096-2.
- NDMI: Hardisky et al. 1983, Photogrammetric Engineering and Remote Sensing 49(1), 85-92 (NIR y 1.55 a 1.75 µm). Corregida el 28 de diciembre de 2026: Gao 1996 usa 0.86 y 1.24 µm.
- NDRE: Gitelson y Merzlyak 1994, DOI 10.1016/S0176-1617(11)81633-0; Barnes et al. 2000.
- NDWI: McFeeters 1996, DOI 10.1080/01431169608948714.
- MNDWI: Xu 2006, DOI 10.1080/01431160600589179.
- NDTI: Lacaux et al. 2007, DOI 10.1016/j.rse.2006.07.012.
- NDCI: Mishra y Mishra 2012, DOI 10.1016/j.rse.2011.10.016.
- FAI: Hu 2009, DOI 10.1016/j.rse.2009.05.012.
- MMRI y MVI: las del resumen.

Antes de terminar, abre los DOI de GNDVI, EVI, NDMI y NDRE en doi.org y confirma que llevan al artículo correcto. Si no puedes abrirlos, dilo en el reporte.

## `calcular_indices()`: argumentos

| Argumento | Acepta |
| --- | --- |
| `escenas` | El resultado de `leer_escenas()`, completo o una parte: `todas`, `todas[1:3]` o `todas[[1]]`. Los métodos `[.escenas` y `[.indices_calculados` conservan la clase y la impresión corta al usar `[`; además, `calcular_indices()` acepta cualquier lista cuyos elementos sean todos de clase `escena`. Una ruta o la tabla de `buscar_escenas()` es un error que pide usar antes `leer_escenas()` |
| `indices` | `"todos"`, familias, nombres o una mezcla, sin distinguir mayúsculas ni acentos. `"todos"` es agua y vegetación, **sin manglares**. Los repetidos se quitan. Un nombre que no existe es un error que muestra los disponibles y menciona `indices()` |
| `nir` | `"B08"` o `"B8A"`. Solo cambia Sentinel-2 |
| `excluir_aerosol` | `TRUE` quita los píxeles con aerosol alto |
| `excluir_sin_clasificar` | `TRUE` quita la clase 7 de la SCL. Solo Sentinel-2 |
| `conservar_sombras` | `TRUE` conserva la clase 2 de la SCL. Solo Sentinel-2. La clase 3, sombra de nube, se excluye siempre |
| `carpeta_temporal` | `NULL` usa la carpeta temporal de R. Con una ruta, la crea si no existe, genera dentro una subcarpeta corta `t_XXXX` para todos los temporales (incluida la máscara del polígono), informa una vez dónde quedaron y la borra al cerrar R con `reg.finalizer(..., onexit = TRUE)` sin tocar nada más de la carpeta del usuario (o al salir de la función si no se calcula ninguna escena) |

- **NDRE y NDCI con Landsat:** si llegaron por `"todos"` o por familia, se omiten y se informa una vez. Si se pidieron por nombre, se avisa y se calcula lo demás. Si no queda ningún índice para una escena, es un error de esa escena.
- **`nir = "B8A"`:** los índices de 10 m se calculan a 20 m con las bandas de 20 m del producto; `nir_estrecho` ocupa el lugar de `nir`. Incluye NDTI, aunque no use NIR, para que todos queden a la misma resolución.
- Si un argumento exclusivo de Sentinel-2 se cambia y ninguna escena es Sentinel-2, se informa que no tiene efecto.

## Reglas de cálculo

Son las de `evaluar_indice_eo()`. El denominador mínimo es 0.005 y L de SAVI es 0.5; no son argumentos. Autorizada una tolerancia de redondeo de `1e-9` únicamente al comparar el denominador mínimo (`den >= 0.005 - 1e-9`, usando valor absoluto en EVI y MVI) para evitar exclusiones espurias por punto flotante (por ejemplo, dos bandas Sentinel-2 que suman exactamente 0.005); las demás comparaciones (`> 1`, `< 0`, `> 0.3` y `[-1, 1]` de EVI) van sin tolerancia.

| Índices | Negativos | Denominador |
| --- | --- | --- |
| Normalizados | Se llevan a 0 | Suma de las dos bandas ≥ 0.005 |
| SAVI | Se llevan a 0; si las dos son negativas, sin dato | nir + rojo + 0.5 ≥ 0.005 |
| EVI | Valor original | Valor absoluto ≥ 0.005 |
| FAI | Valor original | No tiene |
| MMRI | Se llevan a 0 | Tres condiciones: verde + swir1, nir + rojo y \|MNDWI\| + \|NDVI\|, cada una ≥ 0.005 |
| MVI | Se llevan a 0 | \|swir1 − verde\| ≥ 0.005 |

- FAI = nir − [rojo + (swir1 − rojo) × k], con k = (λnir − λrojo) / (λswir1 − λrojo). Las longitudes salen de `meta$longitudes`.
- Si alguna banda del índice es mayor que 1, el píxel se excluye de ese índice.
- EVI fuera de [−1, 1] queda sin dato. MVI no se limita.

## Estado de cada píxel

Es lo que permite explicar cada píxel excluido. Cada índice lleva un ráster de códigos. A cada píxel le toca **un solo código: el primero que se cumpla**, en este orden:

| Código | Significado | Landsat | Sentinel-2 |
| --- | --- | --- | --- |
| 0 | Fuera del polígono | centro del píxel fuera | igual |
| 11 | Sin dato | QA_PIXEL bit 0 o ausente, QA_RADSAT ausente, o alguna banda del índice sin dato | SCL 0 o ausente, o alguna banda sin dato |
| 12 | Nube, sombra, nieve o cirro | QA_PIXEL bits 1, 3, 4 y 5; en OLI también el 2 | SCL 3, 8, 9, 10 y 11; también 2, salvo `conservar_sombras = TRUE` |
| 13 | Saturado o defectuoso | QA_RADSAT: el bit de cada banda del índice (número de banda − 1); además el 11 en OLI y el 9 en TM y ETM+ | SCL 1 |
| 14 | Aerosol alto, solo con `excluir_aerosol = TRUE` | OLI: bits 6 y 7 de SR_QA_AEROSOL, los dos encendidos (192). TM y ETM+: opacidad > 0.3 | AOT > 0.3 |
| 15 | Sin clasificar, solo con `excluir_sin_clasificar = TRUE` | no aplica | SCL 7 |
| 21 | Reflectancia mayor que 1 | alguna banda del índice | igual |
| 22 | Denominador casi cero | regla de la tabla anterior, incluye SAVI con las dos bandas negativas | igual |
| 23 | EVI fuera de −1 a 1 | solo EVI | igual |
| 2 | Válido, con alguna banda negativa llevada a 0 | normalizados, SAVI, MMRI y MVI | igual |
| 3 | Válido, con alguna banda negativa sin ajustar | FAI y EVI | igual |
| 1 | Válido | los demás | igual |

El índice tiene valor solo donde el código es 1, 2 o 3. Los códigos 11 a 15 sumados equivalen a `excluidos_calidad` de los scripts.

Con `excluir_aerosol = TRUE`: si el píxel no tiene dato de aerosol, no se excluye; si la escena no trae aerosol (`NULL`), se avisa que no se pudo aplicar.

## SCL a 10 m

La SCL y, si se excluye por aerosol, la AOT son de 20 m. Para los índices de 10 m se usa el píxel de 20 m que contiene a cada píxel de 10 m, por bloques y sin crear archivos. Son máscaras: ninguna banda se remuestrea.

El recorte de 10 m puede empezar a la mitad de un píxel de 20 m. Por eso la fila y la columna se buscan por coordenadas, no dividiendo entre 2:

```r
filas_scl    <- terra::rowFromY(scl, terra::yFromRow(r10, filas))
columnas_scl <- terra::colFromX(scl, terra::xFromCol(r10, columnas))
```

Comprobado con una escena real recortada con 10 m de desfase: da lo mismo que el vecino más cercano de `terra`.

## Qué devuelve

Una lista de clase `indices_calculados`, siempre lista, con los nombres de las escenas. Cada elemento es una lista de clase `indices_escena`:

| Elemento | Contenido |
| --- | --- |
| `indices` | Lista con `r30`, o con `r10` y `r20` (solo las que tengan índices). `SpatRaster`, una capa por índice con su nombre; sin dato donde el píxel se excluyó |
| `estado` | Misma estructura y mismos nombres de capa, con los códigos de la tabla |
| `negativa` | Misma lista de resoluciones, una capa `REFL_NEGATIVA`: suma de los bits de las bandas con reflectancia negativa |
| `conteo` | `data.frame` con `resolucion` (entero `10L`, `20L`, `30L`), `indice`, `codigo` y `pixeles`, con todos los códigos aunque den 0 |
| `calidad`, `saturacion`, `aerosol`, `poligono` | Los de la escena, sin cambios |
| `meta` | El de la escena, más `calculo`: lista con los argumentos usados (`indices` calculados en esa escena, `nir` como `NA` en Landsat), el denominador mínimo, L de SAVI, la resolución usada por cada índice y las bandas de cada índice |

Bits de `negativa`, iguales en todos los sensores: azul 1, verde 2, rojo 4, nir o nir_estrecho 8, swir1 16, borde_rojo 32. Solo cuentan las bandas que usan los índices pedidos en esa resolución. Hay valor en los píxeles dentro del polígono, con dato en esas bandas y que pasan la máscara de calidad (códigos 11, 12, 14 y 15, y SCL 1; sin QA_RADSAT, como en los scripts); en los demás, sin dato.

`print()` para `indices_calculados`, registrado como S3: por escena, una línea con número, fecha, misión y zona, y debajo una por índice con su resolución y el porcentaje de píxeles válidos dentro del polígono. Cierra con una línea que explica cómo ver un mapa: `terra::plot(res[[1]]$indices$r30$NDVI)`, y aclara que `res` se cambia por el nombre del resultado, con una resolución y un índice que sí existan en ese resultado.

## Memoria, archivos y avance

- Se lee y calcula por bloques de 64 filas como máximo. Se lee cada banda una sola vez por bloque y solo las bandas necesarias.
- Los resultados se escriben en archivos temporales, no en memoria: un GeoTIFF por resolución para `indices` (`FLT4S`, sin dato −9999), otro para `estado` (`INT1U`) y otro para `negativa` (`INT1U`, sin dato 255). Opciones: `COMPRESS=DEFLATE`, `ZLEVEL=1`, `TILED=YES`, `BIGTIFF=IF_SAFER`, `progress = 0`.
- `estado` se escribe sin `NAflag` que choque con sus códigos: el 0 es un valor real.
- Esos temporales deben seguir existiendo mientras se use el objeto, así que **no** se borran al salir de la función: se borran solos al cerrar R (`tempdir()` con `carpeta_temporal = NULL`, o `reg.finalizer(..., onexit = TRUE)` sobre `t_XXXX` cuando se indica `carpeta_temporal`). Es la única excepción a la regla del `on.exit()`. Si el cálculo falla, los de esa escena sí se borran (y si no se calcula ninguna escena con `carpeta_temporal`, se borra `t_XXXX` al salir). La máscara del polígono se borra siempre.
- R solo borra `t_XXXX` si se cierra con normalidad (`q()`). Si se cierra la ventana directamente, se queda. Por eso, al usar de nuevo la misma `carpeta_temporal`, se informa de las `t_XXXX` de otra sesión que contengan únicamente archivos `resp_*.tif`, con su nombre y tamaño. No se borran, porque podrían ser de otra sesión de R abierta.
- La máscara del polígono se hace con `terra::rasterize(touches = FALSE)`, escrita en un temporal `INT1U`, una por resolución.
- Avance: `Calculando 2 de 8 (25 %): nombre` y, dentro de cada escena, `Índices a 10 m: 30 %`, cada 10 % aproximadamente.
- Con una escena Sentinel-2 sin polígono, informar que tardará más y ocupará espacio temporal, y que conviene usar un polígono.
- Si no se puede escribir, el error sugiere revisar el espacio libre del disco.
- Si una escena falla y hay varias, avisa y sigue. Si fallan todas, error.
- Si un índice queda sin ningún píxel válido, avisa cuál y el motivo más frecuente, en palabras.
- Si un archivo de origen se movió o se borró desde que se abrió, el error lo dice y pide volver a usar `leer_escenas()`. Se comprueba con `meta$ruta`, nunca con rutas virtuales `/vsitar/` o `/vsizip/`.
- Si las escenas provienen de otra sesión de R (`saveRDS()` o sesión restaurada, donde `terra` fallaría con `"NULL value passed as symbol address"`), se detecta al inicio y se detiene en español pidiendo volver a abrirlas con `leer_escenas()`. `print()` tampoco muestra ese error técnico.
- Los bits de `QA_RADSAT` se obtienen del número de banda en `meta$bandas$codigo`, no de una tabla fija.
- Los nombres de la lista devuelta salen siempre de `meta$escena` aunque la entrada venga sin nombres; si una escena viene repetida, se calcula una sola vez y se informa.
- Un polígono pequeño en Sentinel-2 puede contener centros de píxel de 10 m y ninguno de 20 m: los índices de 20 m quedan con código 0 en todo, se avisa que el polígono es demasiado pequeño para 20 m y `print()` no divide entre cero.
- En Windows no se puede borrar un archivo que `terra` mantiene abierto: siempre se cierran lectura y escritura antes de borrar la máscara o los temporales de una escena fallida, también si el usuario interrumpe con `Esc` (`on.exit()`).

## Lo que no hace

No guarda archivos del usuario, no calcula media ni otras estadísticas, no revisa el aviso de aerosol de Landsat 8 y 9 y no armoniza. Eso va en `diagnostico()`, `resultados()` y `procesar_multitemp()`. No agregues argumentos para eso.

## Ayuda

Explica con palabras sencillas: qué índices existen y cómo elegirlos; que un índice es un indicador y no una medición directa; qué significa cada código de `estado`; que los resultados son temporales y se pierden al cerrar R; y que no se guardan con `saveRDS()`. La ayuda de manglares lleva las notas del resumen. Mientras no exista `resultados()`, no la menciones como disponible.

## También en esta rama

1. **`NEWS.md` y `README.md`:** faltan `leer_poligono()` y `leer_escenas()`. Agrégalas junto con las dos de esta ficha.
2. **`leer_poligono()` con versiones antiguas de GDAL (3.8):** un `.gpkg` sin sistema de coordenadas no se detecta, porque `terra::crs()` devuelve `ENGCRS["Undefined SRS"...` en vez de vacío, y la superficie sale `Inf`. Trata ese caso como sin sistema de coordenadas, con el mensaje que ya existe. Prueba la detección con el texto, en una función interna, porque con GDAL reciente no se reproduce.

## Diferencias con los scripts

1. Agua, vegetación y manglares se calculan en una sola función.
2. Agrega MMRI y MVI.
3. `excluidos_calidad` se separa en los códigos 11 a 15.
4. Los bits de `negativa` son iguales en todos los sensores.
5. Permite excluir por aerosol en Sentinel-2, TM y ETM+, y la clase 7 de la SCL.
6. No guarda `.qml`, `.aux.xml`, CSV ni citas: eso va en `resultados()`.

## Dependencias

Ninguna nueva.

## Pruebas

Cuentas hechas a mano con azul 0.05, verde 0.08, rojo 0.10, nir y nir_estrecho 0.40, swir1 0.20, borde_rojo 0.15 y longitudes 655, 865 y 1609:

| Índice | Resultado |
| --- | --- |
| NDVI | 0.30 / 0.50 = 0.6 |
| GNDVI | 0.32 / 0.48 = 0.6666667 |
| SAVI | 1.5 × 0.30 / 1.0 = 0.45 |
| EVI | 2.5 × 0.30 / 1.625 = 0.4615385 |
| NDMI | 0.20 / 0.60 = 0.3333333 |
| NDRE | 0.25 / 0.55 = 0.4545455 |
| NDWI | −0.32 / 0.48 = −0.6666667 |
| MNDWI | −0.12 / 0.28 = −0.4285714 |
| NDTI | 0.02 / 0.18 = 0.1111111 |
| NDCI | 0.05 / 0.25 = 0.2 |
| FAI | 0.40 − (0.10 + 0.10 × 210 / 954) = 0.2779874 |
| MMRI | (0.4285714 − 0.6) / (0.4285714 + 0.6) = −0.1666667 |
| MVI | 0.32 / 0.12 = 2.6666667 |

- [ ] Las trece cuentas de la tabla.
- [ ] Cada código de `estado`, con al menos un píxel hecho a propósito, en OLI, TM, ETM+ y Sentinel-2, según aplique.
- [ ] El orden de los códigos: un píxel con nube y reflectancia mayor que 1 es 12; uno fuera del polígono y con nube es 0.
- [ ] Negativos: rojo −0.01 y nir 0.40 da NDVI 1 y código 2; las dos negativas dan código 22 en NDVI y en SAVI; en FAI y EVI se usa el valor original y el código es 3.
- [ ] EVI con nir 0.5, rojo 0.05 y azul 0.2 da 3.75: código 23.
- [ ] MMRI y MVI con cada denominador casi cero: código 22.
- [ ] El bit de saturación de una banda solo excluye los índices que usan esa banda. En TM, `swir1` es la banda 5 (bit 4); en OLI, la 6 (bit 5).
- [ ] El cirro excluye en OLI. El bit 2 no excluye en TM ni ETM+.
- [ ] `conservar_sombras`, `excluir_sin_clasificar` y `excluir_aerosol` cambian solo los píxeles que deben, en cada sensor. Escena sin aerosol: avisa y calcula.
- [ ] SCL a 10 m con el recorte alineado y desfasado 10 m en los dos ejes, comparada con una cuenta hecha por coordenadas.
- [ ] `nir = "B8A"`: todo sale en `r20`, no hay `r10`, y NDVI usa las bandas de 20 m.
- [ ] Selección: `"todos"` sin manglares, `"agua"` con NDVI, `"manglares"`, mezcla, repetidos, minúsculas, `"vegetación"` con acento y nombre inexistente.
- [ ] NDRE y NDCI con Landsat: por `"todos"`, por nombre junto con otro y por nombre solos.
- [ ] La suma de `conteo` por índice es igual al número de celdas, y coincide con contar `estado`.
- [ ] El índice tiene valor exactamente donde `estado` es 1, 2 o 3.
- [ ] El resultado es idéntico con bloques de 7 filas y de 64.
- [ ] `[.escenas` y `[.indices_calculados` conservan su clase y resumen corto en `print()`, y `calcular_indices()` sigue aceptando `todas[1:3]` y listas simples de objetos `escena`.
- [ ] Los resultados no están en memoria; los temporales siguen ahí después de calcular y no queda la máscara; si falla, no queda nada.
- [ ] Dos escenas de sensores distintos; una dañada entre dos; `todas[1]` y `todas[[1]]`.
- [ ] Errores claros: sin argumento, con la tabla de `buscar_escenas()`, con una ruta, y archivo de origen borrado.
- [ ] Las imágenes de entrada no cambian.
- [ ] `indices()`: trece filas, ninguna celda vacía, filtro por familia y familia inexistente.
- [ ] Tolerancia `1e-9` en el denominador mínimo: con Sentinel-2 línea base 05.11, todas las parejas de DN entre 1000 y 1050 que suman 2050 son válidas, y las que suman 2049 dan código 22; `> 1`, `< 0` y `> 0.3` sin tolerancia.
- [ ] Objetos de otra sesión (`saveRDS()` / `readRDS()`): `calcular_indices()` se detiene en español sin `"NULL value passed as symbol address"`, y `print()` tampoco lanza error técnico.
- [ ] Bits de `QA_RADSAT` tomados dinámicamente desde `meta$bandas$codigo`.
- [ ] Nombres del resultado tomados de `meta$escena` incluso con entrada sin nombres, y escena repetida calculada una sola vez informando.
- [ ] Polígono con centros de 10 m y ninguno de 20 m: índices de 20 m con código 0 en todo, aviso claro y `print()` sin división entre cero.
- [ ] Limpieza de lecturas, escrituras, máscaras y temporales ante fallo o interrupción (`on.exit()`).
- [ ] `carpeta_temporal`: archivos escritos dentro de `t_XXXX` (incluida la máscara del polígono), valores idénticos a `NULL`, rutas con espacios y acentos, creación automática si no existe, error claro si no se puede crear o escribir, sin carpeta `t_XXXX` residual si falla, y al terminar un proceso de R aparte `t_XXXX` desaparece conservando intactos los demás archivos del usuario.

El tamaño del bloque se puede cambiar solo en una función interna, para la prueba; no es un argumento de la función exportada.

## Validación de Emmanuel

Calcular los índices de las escenas reales con los polígonos de prueba y comparar una Landsat y una Sentinel-2 contra los mapas de sus scripts originales, píxel por píxel. Anotar el tiempo y la memoria.
