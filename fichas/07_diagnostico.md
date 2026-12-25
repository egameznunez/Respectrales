# Ficha 07: `diagnostico()`

**Rama:** `funcion/diagnostico`, creada a partir de `main`.
**Programada por:** Claude, a petición de Emmanuel (25 de diciembre de 2026).
**Requiere:** ficha 06 unida a `main`.
**Lógica de origen:** la tabla `RESUMEN` y los avisos de aerosol de los scripts de índices de `referencia/` (agua Landsat y vegetación Landsat), y `combinar_chan()`.

## Para qué sirve

Dice qué tan confiable es cada resultado antes de usarlo: estadísticas, píxeles que sirvieron, motivo de los que no y avisos. Solo informa: no cambia los mapas ni quita filas.

```r
diagnostico(indices, buffer_interno = 0, min_pixeles_validos = 30, min_porcentaje_valido = 50)
```

`indices` es el resultado de `calcular_indices()`, completo o en parte. No escribe archivos; la tabla la guardará `resultados()`.

## Qué devuelve

Un `data.frame` de clase `diagnostico`, con una fila por escena, zona e índice. Las columnas están en `?diagnostico`. `print()` muestra las principales y los avisos agrupados.

## Reglas

1. **Estadísticas.** Media, desviación (entre n, como en los scripts), mínimo y máximo, sin los píxeles con banda negativa ajustada a 0 (estado 2). `media_con_ajustados` los incluye. Los negativos sin ajustar de FAI y EVI (estado 3) sí entran.
2. **Porcentaje válido.** Con polígono: válidos entre píxeles de la zona. Sin polígono: válidos entre píxeles con imagen; el borde vacío de la escena y las franjas de Landsat 7 no cuentan, pero se informan en `sin_dato`.
3. **Confianza baja** si pasa cualquiera de estas:
   - la media usa menos de `min_pixeles_validos`;
   - el porcentaje válido es menor que `min_porcentaje_valido`;
   - con `buffer_interno`, quedan menos de `min_pixeles_validos` sin la orilla;
   - la zona no contiene ningún centro de píxel o no tiene píxeles válidos.
4. **Orilla.** `buffer_interno = 1` quita los píxeles que tocan el exterior, también en diagonal; `2`, dos píxeles, y así. Solo agrega las columnas `*_sin_borde`; las demás no cambian. Sin polígono no se aplica.
5. **Varias zonas.** Cada `id_unidad` lleva sus filas. Si dos zonas se enciman, el píxel compartido cuenta en ambas.
6. **Sentinel-2.** Los píxeles sin clasificar (SCL 7) que se conservaron se cuentan en `sin_clasificar_conservado`.

## Aerosol

Se calcula con los píxeles que pasan la máscara de calidad. Los avisos no cambian la columna `confianza`.

| Caso | Aviso |
| --- | --- |
| Landsat 8 y 9, índices de agua | Más del 50 % del agua de la zona tiene aerosol alto. Se compara con la tierra de todo el rectángulo procesado: con menos del 10 %, quizá es limitación del algoritmo; si no, bruma o humo |
| Landsat 8 y 9, vegetación y manglares | Más del 10 % de la tierra de la zona tiene aerosol alto |
| Sentinel-2 | El AOT tiene un solo valor en toda la imagen abierta |
| Landsat 4, 5 y 7 y Sentinel-2 | Sin aviso por cantidad: se informan media, percentil 90 y porcentaje mayor que 0.3 |

Aerosol alto: bits 6 y 7 de `SR_QA_AEROSOL` encendidos. Agua: bit 7 de `QA_PIXEL`.

## Pruebas

Con mapas sintéticos y cuentas a mano: estadísticas con y sin ajustados, conteo por motivo, orilla, varias zonas, zona sin píxeles, escena completa, los cuatro casos de aerosol en sus límites, SCL 7 en 10 y 20 m, y errores. Aparte, con las imágenes reales, comparar con una cuenta independiente.
