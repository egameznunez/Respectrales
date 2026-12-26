# Ficha 09: `procesar_escenas()`

**Rama:** `funcion/procesar-escenas`, creada a partir de `main`.
**Programada por:** Claude, a petición de Emmanuel (25 de diciembre de 2026).
**Requiere:** ficha 08 unida a `main`.
**Lógica de origen:** `ejecutar_lote_linux()` de `comun_eo_linux.R`: una falla no detiene el lote, tabla de estado y tabla con todas las fechas.

## Para qué sirve

Hace todo con una instrucción, sobre una o muchas imágenes, y siempre guarda. No tiene fórmulas ni máscaras propias: usa las mismas funciones internas que `leer_escenas()`, `calcular_indices()`, `diagnostico()`, `resultados()`, `citar_datos()` y `combinar_bandas()`.

```r
procesar_escenas(escenas = getwd(), poligono = NULL, indices = "todos",
                 combinacion = "color_verdadero", lotes = TRUE, nucleos = 1,
                 carpeta_salida = NULL, sobrescribir = FALSE, ...)
```

- `escenas`: lo mismo que acepta `leer_escenas()`.
- `combinacion`: lo mismo que `combinar_bandas()`, o `NULL` para no crear imágenes de color.
- `lotes`: `TRUE`, todas. Número de la tabla de `buscar_escenas()`, fecha `"AAAA-MM-DD"` o nombre de la escena, uno o varios. Con `FALSE` procesa la única que haya; si hay varias, muestra la lista y no procesa nada.
- `...` acepta solo `nir`, `excluir_aerosol`, `excluir_sin_clasificar`, `conservar_sombras`, `buffer_interno`, `min_pixeles_validos`, `min_porcentaje_valido` y `ocho_bits`.

## Reglas

1. **Sensores.** Si las imágenes elegidas mezclan TM (4 y 5), ETM+ (7), OLI (8 y 9) o Sentinel-2, se detiene antes de calcular y da el `lotes = ` de cada grupo.
2. **Fallas.** Si una escena falla, se anota el motivo y siguen las demás. Con una sola escena, se detiene con el error. Si fallan todas, también.
3. **Ya terminadas.** Con `sobrescribir = FALSE`, una escena con su `_resumen.csv` (es lo último que se guarda) se omite solo si corresponde a lo pedido: misma imagen, índices, polígono y opciones, y con sus mapas en la carpeta. Si no corresponde, no se cambia nada y se dice qué difiere. Pedir menos índices de los ya guardados cuenta como terminado.
4. **Imagen de color.** Se hace después de guardar los índices. Si solo ella falla, la escena queda `incompleta` y al repetir se intenta otra vez solo esa parte.
5. **Temporales.** Van en una carpeta `t_XXXX` dentro de `RES_INDICES/` y se borran al terminar cada escena, también si falla o se interrumpe con Esc.
6. **Mismo nombre.** Si dos escenas tienen la misma fecha, misión y zona, se procesa la primera y la otra queda con error.
7. **Varios núcleos.** `nucleos` mayor que 1 abre procesos de R con `parallel`, que viene con R y funciona en Windows. Las escenas se reparten en tandas para poder informar el avance. Si no se pueden abrir, o si abrirían otra copia instalada del paquete, sigue con uno y lo dice. Los resultados son iguales.

## Qué guarda

Lo de `resultados()` en `RES_INDICES/` y lo de `combinar_bandas()` en `RES_COMPOSICIONES/`. Con dos o más escenas, además, en `RES_INDICES/`:

| Archivo | Contenido |
| --- | --- |
| `lote_<AAAAMMDD>_<HHMMSS>_resumen.csv` | Las tablas de todas las fechas juntas, incluidas las que ya estaban |
| `lote_<AAAAMMDD>_<HHMMSS>_estado.csv` | Una fila por escena: `lista`, `ya estaba`, `incompleta` o `error`, con el motivo, los avisos y los minutos |

La fecha y hora en el nombre evitan reemplazar las tablas anteriores. Devuelve, de forma invisible, una lista con `resumen` y `estado`.

## Cambios en otras funciones

- El `_resumen.csv` de `resultados()` gana `area_poligono_ha`, `min_pixeles_validos` y `min_porcentaje_valido`. Hacen falta para la regla 3 y dejan escrito con qué límites se decidió la confianza.
- `parallel` se agrega a `Imports`.
- En `diagnostico()`, cada frase de `aviso` empieza con mayúscula y dice «1 píxel», en singular. Los criterios no cambian.

## Medidas con imágenes completas

Todos los índices y la imagen de color verdadero, sin polígono, un núcleo, en Linux con R 4.3:

| Imagen | Tiempo | Resultados | Disco máximo | Memoria máxima |
| --- | --- | --- | --- | --- |
| Landsat 5 | 269 s | 1.26 GB | 1.9 GB | 1.6 GB |
| Sentinel-2 | 584 s | 3.7 GB | 5.2 GB | 1.8 GB |

## Pendiente para otra ficha

Cuando exista `procesar_multitemp()`, el mensaje de la regla 1 debe mencionarla.

## Pruebas

Con las imágenes sintéticas: mismos valores que las funciones por separado; elegir por número, fecha y nombre; mezcla de sensores; una imagen dañada entre buenas; repetir y omitir; cambio de índices, polígono y opciones; resultados a medias; imagen de color que falla; temporales borrados tras un error y una interrupción; dos núcleos contra uno. Aparte, con imágenes reales, comparar contra las funciones por separado y medir tiempo, memoria y disco.
