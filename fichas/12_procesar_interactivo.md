# Ficha 12: `procesar_interactivo()`

**Rama:** `funcion/procesar-interactivo`, creada a partir de `origin/fichas/procesar-interactivo`.
**Modelo sugerido en Antigravity:** Carbon en alto.
**Requiere:** ficha 11 unida a `main` (ya está).
**Lógica de origen:** `obtener_rutas_entrada()` de los scripts abría ventanas para elegir archivos. Aquí no hace falta leerlos: lo necesario está en esta ficha.

Se exporta una sola función, sin argumentos. **No cambia ningún cálculo ni ninguna función que ya existe**, y ninguna prueba anterior se modifica.

## Para no gastar de más y poder relevarse

Son tres etapas. Cada una deja el paquete funcionando, por si el uso del modelo se acaba y continúa otra IA.

1. Lee solo `CLAUDE.md`, esta ficha y los archivos que nombra cada etapa, al llegar a ella.
2. **Al terminar cada etapa:** corre las pruebas de esa etapa, marca su casilla en `fichas/12_avance.md`, haz commit y `git push`. No empieces otra sin haber subido la anterior.
3. Si una etapa queda a medias, anota en `fichas/12_avance.md` qué falta y qué falla, y súbela con un commit que empiece con `Parcial:`.
4. De las pruebas, muestra solo el resumen final y las que fallen. `devtools::check()` se corre una vez, en la etapa 3.
5. Trabaja una sola IA a la vez. Quien retoma hace primero `git pull` y lee `fichas/12_avance.md`.
6. Si una prueba no da lo que dice esta ficha, no cambies el valor esperado: anótalo en `fichas/12_avance.md` y detente.
7. Si `git push` es rechazado, no uses `--force`: detente y avisa a Emmanuel.
8. No abras ventanas para probar: se quedarían esperando un clic. Las ventanas reales las prueba Emmanuel.

## Qué hace

`procesar_interactivo()` es para quien no escribe código. Pregunta, en este orden: carpeta, imágenes, índices y combinaciones de bandas, polígono, dónde guardar y confirmación. Después llama a `procesar_escenas()` o a `procesar_multitemp()` y muestra la instrucción equivalente para copiarla.

- Cancelar en cualquier paso termina sin crear ni cambiar ningún archivo.
- Si no se pueden abrir ventanas, hace las mismas preguntas en la consola.

## Etapa 1. Las ventanas: `R/ventanas.R`

Todas son internas. El resto de la función solo pregunta por medio de ellas, para poder simular las respuestas en las pruebas.

| Función | Qué hace |
| --- | --- |
| `hay_persona()` | `interactive()` |
| `leer_linea(texto)` | `readline(texto)` |
| `tipo_de_ventanas()` | `"windows"`, `"tk"` o `"consola"` |
| `elegir_carpeta(titulo)` | ruta, o `NULL` si se cancela |
| `elegir_archivo_poligono(titulo)` | ruta, o `NULL` si se cancela |
| `elegir_de_lista(opciones, titulo, varias = FALSE)` | posiciones elegidas (enteros, en orden), o `NULL` si se cancela o no se elige nada |

**`tipo_de_ventanas()`**: `"windows"` si `.Platform$OS.type` es `"windows"`. `"tk"` si se cumple todo, en este orden: `DISPLAY` no está vacía, `capabilities("tcltk")` es `TRUE`, `requireNamespace("tcltk", quietly = TRUE)` y `suppressWarnings(tcltk::.TkUp)` es `TRUE`. Si no, `"consola"`.

**Qué se usa en cada caso:**

| | Windows | Tk |
| --- | --- | --- |
| Carpeta | `choose.dir(caption = )` | `tcltk::tk_choose.dir(caption = )` |
| Archivo | `choose.files(caption = , multi = FALSE, filters = , index = 1)` | `tcltk::tk_choose.files(caption = , multi = FALSE, filters = )` |
| Lista | `ventana_lista_tk()`; si Tcl/Tk falla, `utils::select.list(graphics = TRUE)` | `ventana_lista_tk()`, propia (ver abajo) |

- Los títulos dicen qué hacer, como en los scripts de Emmanuel ("Paso 1: elija el archivo _MTL.txt de la escena"), y la explicación va dentro de la ventana también en Windows.
- `choose.dir()` y `choose.files()` solo existen en Windows: escritas con `utils::`, el `check()` avisa en Linux. Se llaman con `getExportedValue("utils", "choose.dir")(...)`.
- `filters` es una matriz de una fila y dos columnas. Windows: `"Polígonos (*.shp, *.kml, *.kmz, *.gpkg)"` y `"*.shp;*.kml;*.kmz;*.gpkg"`. Tk: `"Polígonos"` y `".shp .kml .kmz .gpkg .SHP .KML .KMZ .GPKG"`, porque en Linux distingue mayúsculas.
- `ventana_lista_tk()` sustituye a `tcltk::tk_select.list()`, que en la prueba de Emmanuel salió demasiado pequeña y cancelaba todo si se aceptaba sin elegir. La ventana propia tiene un ancho mínimo, letra según la altura de la pantalla, la explicación adentro (argumento `texto`), botones "Aceptar" y "Cancelar", y un aviso si se acepta sin elegir. En las listas de una sola opción la primera ya sale marcada, también en Windows. En Tk, el doble clic acepta la opción; se atiende con `after idle`, porque cerrar la ventana a mitad del clic muestra un error de Tk.
- Cancelar devuelve `NA`, `""` o un vector vacío, según la ventana. Todo eso se convierte en `NULL`.
- Las rutas salen con `normalizePath(winslash = "/", mustWork = FALSE)`.
- Si la ventana da error, se informa "No se pudo abrir la ventana. Responde aquí, en la consola." y se pregunta ahí.

**En la consola**, con `leer_linea()`, en español (no uses `menu()` ni `select.list()`, que hablan en inglés):

- Ruta: informa `<titulo>. Escribe la ruta completa, o deja vacío para cancelar.` y pregunta `Ruta: `. Quita espacios y comillas de los extremos, porque Windows copia las rutas entre comillas, y aplica `path.expand()`. Si no existe, informa "No encontré esa carpeta. Revisa la ruta." (o "ese archivo") y repite. Vacío es cancelar.
- Lista: informa el título y las opciones numeradas, y pregunta `Número (0 para cancelar): ` o, si se pueden varias, `Números, por ejemplo 1, 3 (0 para cancelar): `. Los números se separan con comas, punto y coma o espacios. `0` o vacío es cancelar. Si algo no es un número de la lista, o hay más de uno cuando solo se puede uno, informa `No entendí "<texto>". Escribe solo números de la lista.` y repite.

En `DESCRIPTION`, agrega `tcltk` en `Suggests`. Viene con R, no se instala.

**Pruebas** (`tests/testthat/test-ventanas.R`), simulando `tipo_de_ventanas()` como `"consola"` y `leer_linea()` con `testthat::local_mocked_bindings()`:

- con tres opciones y respuestas `"9"`, `"x"`, `"1 2"`, `"2"`, una sola: devuelve `2L`;
- con `"3, 1"`, varias: devuelve `c(1L, 3L)`; con `"0"`: `NULL`;
- una carpeta que no existe y después una que sí, entre comillas: devuelve la segunda; vacío: `NULL`.

## Etapa 2. Las preguntas y la instrucción: `R/asistente.R`

Lee `R/buscar_escenas.R` (qué devuelve), `R/indices.R`, `catalogo_indices()` e `indices_por_grupo()` en `R/catalogo_indices.R`, y `preparar_tabla_lote()` y `elegir_lotes()` en `R/lotes.R`.

Todas son internas. Cada pregunta devuelve `NULL` si se cancela. Los títulos son cortos porque Windows los corta; la explicación larga se da antes con `informar()`.

**`preguntar_todo()`** reúne lo demás y devuelve `NULL` o una lista con `funcion` (texto), `args` (los argumentos de la llamada, con nombre) y `tabla` (las imágenes elegidas).

**1. Carpeta.** Informa "Elige la carpeta donde están tus imágenes. Si no ves la ventana, búscala detrás de R." Título: "Elige la carpeta donde están tus imágenes". Usa `buscar_escenas()` y después `preparar_tabla_lote()`. Los avisos de esta búsqueda se muestran en el momento con `informar()` y se silencian como `warning`: si no, R los guarda para el final y salen dos veces. Si no hay imágenes, lista "No hay imágenes ahí": "Elegir otra carpeta" (repite) o "Cancelar".

**2. Imágenes.** Si hay una sola, no pregunta. Si hay más, informa "Elige las imágenes." con la frase para elegir varias y abre la lista "Imágenes", de varias. La primera opción es "TODAS"; las demás, `2025-03-08  L8  020049` (fecha, misión y zona). Si dos quedan iguales, se les agrega el nombre de la escena, porque la ventana devuelve el texto. Si se elige "TODAS" junto con otras, son todas.

Frase para elegir varias: " Haz clic en cada una; otro clic la quita."; en consola, nada; en Windows sin Tcl/Tk, " Para elegir varias, mantén presionada la tecla Ctrl y haz clic en cada una."

> **Cambio de Emmanuel, 30 de diciembre de 2026.** Las combinaciones de bandas van en la misma lista de los índices, después de las cuatro familias: "COMBINACIÓN DE BANDAS, TODAS: ..." y cada una por separado; `infrarrojo` se muestra como "falso color (infrarrojo)". La lista (paso 5) se pregunta justo después de las imágenes, y luego los pasos 3 y 4, porque el paso 3 solo hace falta si hay índices.
>
> - Solo combinaciones: `combinar_bandas()`, con las elegidas y cualquier mezcla de satélites. La instrucción equivalente usa `buscar_escenas()`, `leer_escenas()` y `combinar_bandas()`.
> - Índices y combinaciones de un solo grupo: `procesar_escenas()`, con `combinacion` igual a las elegidas más el color verdadero.
> - Índices y combinaciones de Landsat distintos: `procesar_multitemp()` y después `combinar_bandas()`.
> - Solo índices: como antes.

**3. Qué función usar**, según `grupo` de las elegidas. No lo pregunta si hay un solo grupo:

- **Un grupo:** `procesar_escenas`.
- **Sentinel-2 con Landsat:** informa "Elegiste imágenes de Sentinel-2 y de Landsat. Sus valores no se deben comparar: elige solo las de un satélite." Lista "No se pueden mezclar": "Volver a elegir" (regresa al paso 2, sin buscar otra vez) o "Cancelar".
- **Varios grupos de Landsat:** informa "Elegiste Landsat de sensores distintos. Se pueden comparar: los índices de vegetación de Landsat 7 se ajustan para parecerse a Landsat 8 y 9. Esta opción no crea imágenes de color." Sin Landsat 7, el texto es "Elegiste Landsat de sensores distintos. Se pueden comparar. Esta opción no crea imágenes de color." Lista "Landsat distintos": "Comparar las fechas" (`procesar_multitemp`), "Volver a elegir" o "Cancelar".

**4. Polígono.** Lista "¿Recortar a tu zona?": "Sí, elegir mi polígono" o "No, la imagen completa (tarda más)". Título del archivo: "Elige el polígono de tu zona (.shp, .kml, .kmz o .gpkg)". El archivo se revisa ahí mismo con `leer_poligono()`: si falla, informa "Ese archivo no sirve. " seguido del mensaje y vuelve a la lista. Si se cancela al elegir el archivo, se cancela todo. En `args` va la ruta, no el polígono leído.

**5. Índices.** Informa "Elige los índices: un grupo o los que quieras." con la frase para elegir varias. Lista "Índices", de varias: primero las cuatro familias en mayúsculas con sus siglas (`VEGETACIÓN Y AGUA: NDVI, GNDVI, ...`, `VEGETACIÓN: ...`, `AGUA: ...`, `MANGLARES: ...`), con claves `todos`, `vegetacion`, `agua` y `manglares`; después cada índice (`NDVI - Índice de vegetación de diferencia normalizada`). Si no hay Sentinel-2 entre las elegidas, no aparecen NDRE ni NDCI, tampoco en las siglas de las familias. Todo sale del catálogo, nada se escribe a mano. Se quita lo repetido: `todos` incluye `vegetacion` y `agua`, y una familia incluye sus índices. Primero van las familias. `vegetacion` y `agua` juntas se conservan, no se cambian por `todos`.

**6. Dónde guardar.** Lista "¿Dónde guardar?": "Junto a las imágenes" (`carpeta_salida = NULL`) o "Elegir otra carpeta" (título "Elige la carpeta para guardar los resultados").

**7. Confirmar.** Informa el resumen y abre la lista "¿Empezar?": "Sí, empezar" o "No, cancelar".

```
Esto es lo que elegiste:
  Imágenes: 2 (L7, L8), del 2018-07-20 al 2023-08-25
  Zona: la imagen completa
  Índices: agua, NDMI
  Guardar en: junto a cada imagen
```

Con una sola fecha, termina en "del 2023-08-25". La zona lleva la ruta completa. Con `procesar_multitemp()` se agrega "  Comparación: Landsat de sensores distintos, sin imagen de color".

**`lotes`** no usa el número, porque cambia al agregar imágenes. Si son todas, no se escribe. Si ninguna imagen sin elegir comparte fecha con las elegidas, son las fechas, ordenadas y sin repetir. Si no, los nombres (`escena`).

**`texto_comando(elegido)`** escribe la instrucción a partir de la misma `args` con la que se llama a la función, para que nunca digan cosas distintas. Omite los que son `NULL`. Las comillas y diagonales invertidas dentro de un texto se escapan; los acentos se dejan. No uses `deparse()`, que los cambia por códigos en algunas computadoras.

```
procesar_escenas(
  escenas = "C:/mis imágenes",
  indices = c(
    "agua",
    "NDMI"
  ),
  lotes = "2023-08-25"
)
```

**Pruebas** (`tests/testthat/test-asistente.R`):

- `texto_comando()` con una ruta que lleva espacio, acento y comillas: al leerla con `parse()` y evaluar sus argumentos, se obtienen los mismos valores;
- `lotes` con escenas A y B del 2020-01-01 y C del 2021-05-05: todas, `NULL`; C, `"2021-05-05"`; A y B, `"2020-01-01"`; A y C, `c("A", "C")`;
- función: OLI con OLI, `procesar_escenas` sin preguntar; TM con OLI, `procesar_multitemp`; S2 con OLI, vuelve a elegir; cancelar en cada lista, `NULL`;
- índices: `todos`, `agua`, NDVI y MVI dan `c("todos", "MVI")`; `agua`, NDVI y NDMI dan `c("agua", "NDMI")`; hay 17 opciones con Sentinel-2 y 15 sin él;
- una carpeta vacía y después una con imágenes; un archivo que no es polígono y después uno que sí: termina con los segundos;
- dos imágenes con la misma fecha, misión y zona tienen textos distintos en la lista.

## Etapa 3. La función: `R/procesar_interactivo.R`

```r
procesar_interactivo <- function()
```

1. Si `hay_persona()` es `FALSE`, se detiene: "procesar_interactivo() necesita a una persona que responda y R se está ejecutando solo. Abre R o RStudio y escribe procesar_interactivo(), o usa procesar_escenas()."
2. Llama a `preguntar_todo()`. Si da `NULL`, informa "No se procesó nada: cancelaste o no elegiste ninguna opción." y devuelve `NULL` de forma invisible.
3. Con `on.exit()`, para que salga aunque algo falle o la persona interrumpa, informa "Para repetirlo sin ventanas, copia esto:", una línea vacía, `library(Respectrales)` y `texto_comando()`.
4. Llama a la función con `do.call(elegido$funcion, elegido$args)` y devuelve su resultado de forma invisible. Se le pasa la carpeta y no la tabla, igual que en la instrucción que se muestra, para que los dos caminos den lo mismo.

**Pruebas** (`tests/testthat/test-procesar_interactivo.R`), con copias de `oli` y `etm` en una carpeta temporal que lleve espacio y acento:

- cancelar en cada uno de los pasos: devuelve `NULL` y la carpeta queda con los mismos archivos;
- con `oli`, NDVI y otra carpeta de salida: los nombres de los archivos y los valores del mapa son iguales a los de `procesar_escenas()` llamada directamente;
- con `oli` y `etm`, comparar fechas: crea `RES_MULTITEMP/` y no crea `RES_INDICES/`;
- si el cálculo falla, la instrucción se muestra de todos modos;
- sin una persona, se detiene con el mensaje del punto 1.

**Ayuda.** Título: "Procesar imágenes con ventanas, sin escribir código". Explica los pasos, que cancelar no cambia nada, cómo elegir varias y que la ventana puede quedar detrás de R. Di también que con los índices crea la imagen de color verdadero, salvo al comparar Landsat distintos; que para lo demás (meses, varios núcleos, tres bandas propias, volver a hacer resultados) se usan `procesar_escenas()` o `procesar_multitemp()`, y que se debe ejecutar sola, no junto con las líneas que siguen, porque en la consola las tomaría como respuestas. Qué devuelve: lo mismo que esas funciones, o `NULL` si se cancela. Ejemplo dentro de `\dontrun{}`.

En `@seealso` de `procesar_escenas()` agrega la función nueva. Actualiza `NEWS.md` y `README.md` como se hizo con `procesar_multitemp()`.

## Al terminar

`devtools::document()`, `devtools::test()` y `devtools::check()`, con 0 errores y 0 advertencias. Entrega los archivos cambiados, el resumen de las pruebas y del `check()` copiado tal cual, y las dudas. No unas a `main`.
