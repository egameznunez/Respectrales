# Ficha 10: armonización de Landsat 7 (primera parte de `procesar_multitemp()`)

**Rama:** `funcion/armonizacion`, creada a partir de `origin/fichas/armonizacion`.
**Modelo sugerido en Antigravity:** Carbon en alto.
**Requiere:** ficha 09 unida a `main` (ya está).
**Lógica de origen:** no está en los scripts. Viene de Jensen et al. 2026 y Roy et al. 2016; las decisiones están en `RESUMEN_Respectrales.md`, sección "Armonización".

Es una pieza interna: **no se exporta ninguna función, no se agregan argumentos a las que ya existen ni dependencias.** `procesar_multitemp()`, el CSV, los mapas y las citas de la armonización van en la ficha 11.

## Para no gastar de más y poder relevarse

El trabajo se divide en cuatro etapas. Cada una deja el paquete funcionando, por si el uso del modelo se acaba a la mitad y continúa otra IA.

1. Lee solo esto: `CLAUDE.md`, esta ficha, la sección "Armonización" del resumen y, al llegar a la etapa 4, `calcular_una_escena()` y `evaluar_formula_candidatos()` en `R/calcular_indices.R`. No hay scripts que revisar.
2. **Al terminar cada etapa:** corre las pruebas de esa etapa, marca su casilla en `fichas/10_avance.md`, haz commit y `git push`. No empieces otra etapa sin haber subido la anterior.
3. Si una etapa queda a medias, anota en `fichas/10_avance.md` qué falta y qué falla, y súbela igual con un commit que empiece con `Parcial:`.
4. De las pruebas, muestra solo el resumen final y las que fallen. `devtools::check()` se corre una vez, en la etapa 4.
5. Trabaja una sola IA a la vez. Quien retoma hace primero `git pull`, lee `fichas/10_avance.md` y corre las pruebas antes de cambiar algo.

## Regla general

Se ajusta solo **Landsat 7 (ETM)**, para que se parezca a Landsat 8 y 9 (OLI). Nunca se ajustan TM, OLI ni Sentinel-2.

**La reflectancia original decide qué píxeles son válidos.** Máscaras, `estado` 0 a 15 y 21, códigos 1, 2 y 3 y la capa `REFL_NEGATIVA` salen igual con armonización y sin ella. Solo cambia el valor del índice.

| Índice | `"jensen2026"` | `"roy2016"` |
| --- | --- | --- |
| NDVI, EVI | polinomio sobre el índice | recta por banda |
| GNDVI, SAVI, NDMI | recta por banda | recta por banda |
| NDWI, MNDWI, NDTI, FAI | sin ajustar; recta por banda con `armonizar_agua = TRUE` | igual que en `"jensen2026"` |
| MMRI, MVI | sin ajustar | sin ajustar |

Con `"ninguno"` no se ajusta nada.

## Etapa 1. Coeficientes

Archivo nuevo `R/armonizacion.R`, con `coeficientes_armonizacion(metodo)`. Van con todos sus dígitos. Un comentario indica la fuente de cada tabla.

**Jensen et al. 2026**, DOI 10.1088/1748-9326/aec6b3, archivo `conus-coefficients.csv` de landsat-harmonization.earth (CC BY 4.0), dirección `L7_to_L8`.

Polinomio `y = b0 + b1*x + b2*x^2 + b3*x^3`:

| | b0 | b1 | b2 | b3 |
| --- | --- | --- | --- | --- |
| NDVI | 0.0054707061849370575 | 1.2289337840639405 | -0.3196664815824306 | 0.05754890717804528 |
| EVI | 0.017392331910862424 | 1.08119520651411 | -0.1660103303647702 | 0.027096608540091438 |

Recta `y = b0 + b1*x`:

| Banda | b0 | b1 |
| --- | --- | --- |
| azul | 0.0017970652445072899 | 0.8837077885716829 |
| verde | 0.005391496327775858 | 0.9138923526235012 |
| rojo | 0.0012672091502530791 | 0.9386995665209721 |
| nir | 0.026380730396490026 | 0.9407437632945115 |
| swir1 | 0.016745357953014794 | 0.9271375191173314 |

**Roy et al. 2016**, DOI 10.1016/j.rse.2015.12.024, tabla 2, reflectancia de superficie, regresión OLS:

| Banda | b0 | b1 |
| --- | --- | --- |
| azul | 0.0003 | 0.8474 |
| verde | 0.0088 | 0.8483 |
| rojo | 0.0061 | 0.9047 |
| nir | 0.0412 | 0.8462 |
| swir1 | 0.0254 | 0.8937 |

Pruebas: los valores de las tres tablas, y que los de Jensen, redondeados a cuatro decimales, sean los del resumen. No uses los polinomios por banda ni la dirección `L8_to_L7`.

## Etapa 2. Ajustar valores

En el mismo archivo, funciones que reciben y devuelven vectores, sin abrir archivos:

- `ajustar_indice(x, b)`: aplica el polinomio donde `x >= 0`. Los negativos quedan sin cambio y `NA` sigue siendo `NA`.
- `ajustar_bandas(b_p, metodo)`: aplica la recta a cada banda de una lista con nombres.

La recta se aplica así:

- **GNDVI, SAVI, NDMI, NDWI, MNDWI, NDTI y NDVI con Roy:** una banda negativa se lleva primero a 0, como en el índice sin armonizar, y después se ajusta.
- **FAI y EVI con Roy:** se ajusta el valor original, aunque sea negativo.

Pruebas, con tolerancia 1e-10. Bandas originales: azul 0.04, verde 0.07, rojo 0.06, nir 0.30, swir1 0.18. Los valores se calcularon aparte, no con el paquete:

| Índice | Sin armonizar | `"jensen2026"` | `"roy2016"` |
| --- | --- | --- | --- |
| NDVI | 0.666666666667 | 0.699737431799 | 0.660242740025 |
| EVI | 0.441176470588 | 0.464405279893 | 0.418804010616 |
| GNDVI | 0.621621621622 | 0.632963669030 | 0.624596342373 |
| SAVI | 0.418604651163 | 0.434686029418 | 0.411503059237 |
| NDMI | 0.250000000000 | 0.253890944977 | 0.226029759456 |
| NDWI | -0.621621621622 | -0.632963669030 | -0.624596342373 |
| MNDWI | -0.440000000000 | -0.451655445111 | -0.464084858536 |
| NDTI | -0.076923076923 | -0.092749005536 | -0.060662865677 |
| FAI | 0.218787878788 | 0.223269817823 | 0.206967685535 |

Además: con Jensen, un índice de 0.5 da 0.547214591219 en NDVI y 0.519874428644 en EVI; −0.2 sigue en −0.2; 0 da `b0`. SAVI con nir 0.30 y rojo −0.01 da 0.569232552270 con Jensen.

**FAI ajustado usa las longitudes de onda de OLI** (`longitudes_landsat("OLI")`), porque las bandas ya representan a OLI. Los valores de la tabla lo consideran.

## Etapa 3. Decidir qué se ajusta

`plan_armonizacion(grupo, indices, metodo, armonizar_agua)` devuelve un `data.frame` con una fila por índice, en el orden recibido:

| Columna | Contenido |
| --- | --- |
| `indice` | sigla |
| `forma` | `"indice"`, `"banda"` o `"ninguna"` |
| `armonizado` | `TRUE` o `FALSE` |
| `motivo` | uno de los textos de abajo |

| Caso, en este orden | `motivo` |
| --- | --- |
| `metodo = "ninguno"` | No se pidió armonizar |
| grupo OLI | Landsat 8 y 9 son la referencia |
| grupo TM | Landsat 4 y 5 no se armonizan |
| manglares | Los índices de manglares no se armonizan |
| agua, con `armonizar_agua = FALSE` | Los índices de agua no se armonizan |
| agua, con `armonizar_agua = TRUE` | Ajustado por banda; sin validación para agua |
| GNDVI, SAVI, NDMI | Ajustado por banda; sin validación publicada |
| NDVI, EVI con Jensen | Ajustado sobre el índice |
| NDVI, EVI con Roy | Ajustado por banda |

El NDVI siempre cuenta como vegetación, aunque se pida con la familia `"agua"`. Con Sentinel-2 o con un `metodo` desconocido se detiene con `detener()`.

Pruebas: cada fila de la tabla y los dos errores.

## Etapa 4. Conectar con el cálculo

- `calcular_una_escena()` recibe la opción en `args$armonizacion`: `NULL`, o una lista con `metodo` y `armonizar_agua`. `calcular_indices()` y `procesar_escenas()` no la mandan, así que siguen igual.
- El índice se evalúa primero con la reflectancia original, como hoy. En los píxeles que quedaron con valor:
  - forma `"indice"`: se aplica `ajustar_indice()`;
  - forma `"banda"`: se ajustan las bandas y se vuelve a evaluar la fórmula con `evaluar_formula_candidatos()`. Se usa el valor nuevo y se conserva el `estado` de la primera evaluación. Solo si la segunda da 22 o 23, el píxel queda sin dato con ese código.
- El conteo se hace con el `estado` final.
- `meta$calculo$armonizacion` guarda `metodo`, `armonizar_agua`, la tabla de la etapa 3 y los coeficientes usados. Con `NULL` no se agrega ese elemento.
- No repitas las fórmulas de los índices en `R/armonizacion.R`.

Pruebas, con las imágenes de `tests/testthat/fixtures/esc/`:

1. Sin la opción, los valores, `estado`, `negativa`, `conteo` y `meta` son iguales a los de `calcular_indices()` para etm, oli, tm y s2.
2. Con etm y Jensen, NDVI y GNDVI de cada píxel coinciden con cuentas hechas en la prueba desde los DN; `estado` y `negativa` no cambian.
3. Con oli y tm, y con `"ninguno"`, los valores no cambian.
4. NDWI cambia solo con `armonizar_agua = TRUE`. MMRI y MVI no cambian nunca.
5. El resultado es el mismo con bloques de 7 y de 64 filas.
6. Un píxel con índice negativo, uno saturado y uno con nube se comportan como dice la regla general.

Al final: `devtools::document()`, `devtools::test()` y `devtools::check()` con 0 errores y 0 advertencias. Agrega una línea en `NEWS.md`.

## Límites que la ayuda deberá decir (ficha 11)

- Jensen et al. ajustaron pares de Estados Unidos, de abril a octubre de 2013 a 2021. Fuera de esa región y temporada conviene comprobarlo.
- En su prueba, el error de NDVI bajó de 0.060 a 0.048: sirve para promedios y tendencias, no para comparar píxeles sueltos.
- Los coeficientes de Roy et al. son anteriores a la Collection 2.
