# Avance de la ficha 11

Se actualiza al terminar cada etapa, en el mismo commit. Quien retome el trabajo empieza aquí. Se borra antes de unir la rama a `main`.

- [x] Etapa 1. Compartir las piezas de `procesar_escenas()`
- [x] Etapa 2. Que los resultados digan qué se ajustó
- [ ] Etapa 3. La función
- [ ] Etapa 4. Ayuda, documentos y `check()`

**Última IA que trabajó:** Antigravity (Carbon en alto).
**Qué falta o qué falla:** etapas 3 y 4 pendientes; etapas 1 y 2 listas y probadas (`test-procesar_multitemp.R`, `test-procesar_escenas.R`, `test-resultados.R` y `test-citar_datos.R` con 0 fallos y 0 advertencias).
**Dudas para Emmanuel:** ninguna.

## Decisiones confirmadas por Emmanuel (25 de diciembre de 2026)

1. **Ubicación de pruebas nuevas:** crear `tests/testthat/test-procesar_multitemp.R` desde la etapa 1 y poner ahí la prueba del mensaje de mezcla de sensores. No modificar las pruebas que ya existen.
2. **Etiqueta `ARMONIZACION` en `.aux.xml` (etapa 2):** cuando `armonizado = TRUE`, el formato es `"<metodo>. <nota>. <coeficientes>"`, sin punto final después de los coeficientes. Las bandas van en el orden de `bandas_landsat` en `catalogo_indices()`, con el mismo texto que la columna `coeficientes_armonizacion`.
3. **Mensaje del filtro `meses` (etapa 3):** meses siempre en orden de enero a diciembre y usando `"septiembre"`, nombrando los meses pedidos. Singular y plural:
   - `"De 8 imágenes, 3 son de febrero y marzo."`
   - Si queda una sola: `"De 8 imágenes, 1 es de los meses que pediste."`
   - Si solo había una: `"De 1 imagen, 1 es de los meses que pediste."`
