# Ficha 08: `resultados()`

**Rama:** `funcion/resultados`, creada a partir de `main`.
**Programada por:** Claude, a petición de Emmanuel (25 de diciembre de 2026).
**Requiere:** ficha 07 unida a `main`.
**Lógica de origen:** el BLOQUE 5 de los scripts de índices de `referencia/`: paletas, `escribir_qml()`, `escribir_qml_negativa()`, `escribir_qml_aerosol()`, `escribir_aux()`, resumen CSV y `CITA.txt`.

## Para qué sirve

Guarda lo que calculó `calcular_indices()`, que hasta entonces es temporal.

```r
resultados(indices, carpeta_salida = NULL, sobrescribir = FALSE, ...)
```

`...` acepta solo `buffer_interno`, `min_pixeles_validos` y `min_porcentaje_valido`, de `diagnostico()`. Otro nombre detiene la función con un mensaje claro. Devuelve, de forma invisible, la misma tabla del CSV con la ruta completa de cada mapa.

## Archivos

En `RES_INDICES/<AAAAMMDD>_<misión>_<zona><sufijo>/`, junto a la imagen o en `carpeta_salida`. Todos empiezan con `<AAAAMMDD>_<misión>_`.

| Archivo | Contenido |
| --- | --- |
| `<INDICE>_<res>m.tif` | Float32, sin dato −9999 |
| `REFL_NEGATIVA_<res>m.tif` | INT1U, sin dato 255; bits por banda de `calcular_indices()` |
| `AEROSOL_ALTO_30m.tif` | Landsat 8 y 9: 1 aerosol alto, 0 no alto, 255 sin dato |
| `AEROSOL_30m.tif`, `AEROSOL_20m.tif` | Opacidad en Landsat 4, 5 y 7; AOT en Sentinel-2. Float32 |
| `.qml` y `.tif.aux.xml` de cada mapa | Colores; estadísticas y metadatos |
| `resumen.csv` | Tabla de `diagnostico()` y datos del cálculo |
| `CITA.txt` | `citar_datos()$texto` |

## Reglas

1. Los valores de cada mapa son los de `calcular_indices()`, sin cambios. Las capas de aerosol solo llevan dato dentro del polígono y donde pasa la máscara de calidad, como en los scripts.
2. **Todo o nada por escena.** Se escribe en una carpeta provisional `t_XXXX` dentro del destino y al final se mueve; el CSV va al último. Si algo falla antes de mover, no queda nada nuevo.
3. **Sin sobrescribir**, si ya existe alguno de los archivos, no se guarda nada de esa escena. **Con `sobrescribir = TRUE`** se reemplazan los del mismo nombre y se avisa si quedan mapas de un cálculo anterior fuera del nuevo resumen.
4. Con varias escenas, si una falla se avisa y siguen las demás.
5. Las estadísticas del `.aux.xml` describen el mapa: todos sus píxeles con dato, incluidos los ajustados y todas las zonas. Las del CSV son las de `diagnostico()`.
6. **CSV:** separado por comas, punto decimal, UTF-8 con marca para que Excel lea los acentos.
7. Rutas de hasta 240 caracteres, contando la carpeta provisional.
8. `grDevices`, que viene con R, da los colores de `REFL_NEGATIVA`, como en los scripts.

## Colores

Los de los scripts. El NDVI tenía dos escalas: usa la de agua si se calculó con índices de agua y sin otros de vegetación, y la de vegetación en los demás casos.

MMRI, MVI y las capas `AEROSOL` no tenían escala en los scripts. Estas son nuevas, solo para ver el mapa:

| Capa | Cortes | Colores |
| --- | --- | --- |
| MMRI | −1, −0.6, −0.3, 0, 1 | verde oscuro, verde, verde claro, gris, café |
| MVI | 0, 1.5, 3, 4.5, 10, 16.5 | gris, ocre, verde claro, tres verdes cada vez más oscuros |
| AEROSOL | 0, 0.1, 0.2, 0.3, 0.6 | crema a café |

El MVI llega a 16.5 porque el manglar se reportó entre 4.5 y 16.5 (Baloloy et al. 2020, citado en DOI 10.5194/isprs-archives-XLVIII-4-W6-2022-391-2023). Es una guía para los colores, no una clasificación.

## Qué no hace

No guarda el ráster `estado` ni las composiciones de color, y no une varias escenas en un solo CSV; eso último irá en `procesar_escenas()`.
