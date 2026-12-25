# Reglas para trabajar en Respectrales

Valen para cualquier IA que toque este repositorio: Antigravity, Claude Code u otra.

## Antes de escribir código

1. Lee completo `RESUMEN_Respectrales.md`: ahí están las decisiones.
2. Lee la ficha de la tarea en `fichas/`.
3. Lee los scripts originales que indique la ficha, en `referencia/`. Esa carpeta es local, no se sube y no se modifica.

Si la ficha, el resumen y los scripts se contradicen, detente y pregunta a Emmanuel. No elijas por tu cuenta.

## Lo que no se hace

- No cambiar fórmulas, máscaras, umbrales, coeficientes, nombres ni valores por defecto.
- No remuestrear bandas.
- No agregar funciones exportadas, argumentos ni dependencias que la ficha no pida.
- No borrar, omitir ni debilitar una prueba para que pase.
- No inventar resultados: si una prueba no se corrió, dilo.
- No subir imágenes satelitales, resultados, contraseñas ni datos personales.
- No nombrar instituciones en autoría, citas ni metadatos, aunque los scripts originales lo hagan.

## Git

- Una función por rama: `funcion/buscar-escenas`. Nunca dos agentes en la misma rama.
- No trabajar directo en `main`. Se une solo cuando Emmanuel aprueba.
- Mensajes de commit cortos y en español.

## Código en R

- Un archivo por función exportada (`R/buscar_escenas.R`). Las internas, agrupadas por tema (`R/metadatos_landsat.R`).
- Nombres en español, con guion bajo, sin acentos ni ñ.
- Llamar a otros paquetes con `paquete::funcion()`. Nada de `library()`, `require()`, `setwd()`, `<<-` hacia el entorno global ni `options()` sin restaurar.
- Rutas con `file.path()` y `normalizePath(winslash = "/")`. Deben funcionar con espacios, acentos y OneDrive.
- Nada que dependa de Linux: ni programas externos (`tar`, `gdal_*`), ni `/dev/shm`, ni `mclapply`.
- Leer los ráster por bloques, para computadoras con poca memoria.
- Temporales en `tempfile()`, y borrarlos con `on.exit()`.
- Nunca sobrescribir archivos del usuario salvo con `sobrescribir = TRUE`. Nunca modificar las imágenes de entrada.
- En las cadenas de texto del código, los acentos van como `\u00e1`, para que `devtools::check()` no avise. En los comentarios de roxygen se escriben normales.

## Mensajes para el usuario

El usuario no programa. Cada error dice qué pasó y qué hacer, sin tecnicismos:

> No encontré imágenes en C:/imagenes. Revisa que la carpeta tenga archivos .zip, .tar o carpetas .SAFE.

Usar `message()` para informar, `warning()` para algo que afecta el resultado y `stop(..., call. = FALSE)` para detener.

Cuando a una función exportada con argumento obligatorio se la llame sin ese argumento, detenerse con la función interna de `R/mensajes.R` (`call. = FALSE`) mostrando cuatro líneas que enseñen a usarla: qué falta, `Estructura:` con la función y sus valores por defecto generada con `formals()`, `Ejemplo:` y `Para ver la ayuda completa: ?funcion`.

## Documentación y pruebas

- Toda función exportada lleva ayuda en español: título, descripción, cada argumento con su valor por defecto, qué devuelve y un ejemplo.
- Los ejemplos que necesitan imágenes van en `\dontrun{}`.
- Las pruebas usan archivos sintéticos pequeños en `tests/testthat/fixtures/`, menores de 100 KB cada uno.
- Los valores numéricos se comparan con cuentas hechas a mano, no con lo que devuelve el propio código.

## Al terminar una tarea

Correr `devtools::document()`, `devtools::test()` y `devtools::check()`. La tarea está lista con 0 errores y 0 advertencias. Entregar:

1. Archivos creados o cambiados.
2. Resultado de las pruebas y del `check()`, copiado tal cual.
3. Dudas, y cualquier punto de la ficha que no se cumplió.
