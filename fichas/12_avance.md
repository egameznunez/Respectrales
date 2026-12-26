# Avance de la ficha 12

- [x] Etapa 1. Las ventanas
- [x] Etapa 2. Las preguntas y la instrucción
- [x] Etapa 3. La función, su ayuda y la revisión completa

## Notas para quien continúe

Decisiones confirmadas por Emmanuel (26 de diciembre de 2026):

- En `args` conservar `poligono` y `carpeta_salida` aunque sean `NULL` (usando `list(poligono = NULL, ...)`). `lotes` solo se agrega cuando no son todas las imágenes.

- Cancelar en el selector de archivo (paso 4) o en el selector de carpeta de salida (paso 6) cancela todo el asistente y devuelve `NULL`. Solo se regresa a la lista cuando el archivo de polígono elegido no sirve.
- Si se eligen juntas las familias `vegetacion` y `agua` sin marcar `todos`, se conservan como `c("vegetacion", "agua")` (no se reemplazan por `"todos"`).
- Título de la ventana para elegir polígono: `"Archivo del polígono"`.
- Resumen del paso 7 cuando todas las imágenes elegidas comparten una sola fecha (1 o más imágenes): `"  Imágenes: <n> (<misiones>), del <fecha>"`.
- En el resumen del paso 7, `Zona:` muestra la ruta completa del archivo del polígono cuando se elige uno (o `"la imagen completa"` si no).
- Con `procesar_multitemp()`, agregar una quinta línea al final del resumen: `"  Comparación: Landsat de sensores distintos, sin imagen de color"`. Con `procesar_escenas()` no se agrega nada.
- Agregar en `tests/testthat/test-asistente.R` una prueba del resumen con una sola fecha y otra con la quinta línea de `procesar_multitemp()`.
