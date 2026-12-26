# Ficha 11: `procesar_multitemp()`

**Rama:** `funcion/procesar-multitemp`, creada a partir de `origin/fichas/procesar-multitemp`.
**Modelo sugerido en Antigravity:** Carbon en alto.
**Requiere:** fichas 09 y 10 unidas a `main` (ya están).
**Lógica de origen:** no está en los scripts. Reutiliza `procesar_escenas()` y la armonización interna; las decisiones están en `RESUMEN_Respectrales.md`.

Se exporta una sola función nueva. **`procesar_escenas()`, `resultados()` y las demás deben dar exactamente lo mismo que antes:** ninguna prueba que ya existe se modifica.

## Para no gastar de más y poder relevarse

El trabajo se divide en cuatro etapas. Cada una deja el paquete funcionando, por si el uso del modelo se acaba a la mitad y continúa otra IA.

1. Lee solo esto: `CLAUDE.md`, esta ficha, la sección "Armonización" del resumen y los archivos que nombra cada etapa, al llegar a ella. No hay scripts que revisar.
2. **Al terminar cada etapa:** corre las pruebas de esa etapa, marca su casilla en `fichas/11_avance.md`, haz commit y `git push`. No empieces otra etapa sin haber subido la anterior.
3. Si una etapa queda a medias, anota en `fichas/11_avance.md` qué falta y qué falla, y súbela igual con un commit que empiece con `Parcial:`.
4. De las pruebas, muestra solo el resumen final y las que fallen. `devtools::check()` se corre una vez, en la etapa 4.
5. Trabaja una sola IA a la vez. Quien retoma hace primero `git pull`, lee `fichas/11_avance.md` y corre las pruebas antes de cambiar algo.
6. Si una prueba no da lo que dice esta ficha, no cambies el valor esperado ni la tolerancia: anótalo en `fichas/11_avance.md` y detente.
7. Si `git push` es rechazado, no uses `--force`: detente y avisa a Emmanuel.

## Qué hace

```r
procesar_multitemp(escenas = getwd(), poligono = NULL, indices = "todos", meses = NULL,
                   metodo = "jensen2026", armonizar_agua = FALSE,
                   carpeta_salida = NULL, sobrescribir = FALSE, ...)
```

Compara varias fechas de Landsat: busca las imágenes, se queda con los meses pedidos, calcula los índices, ajusta Landsat 7 para que se parezca a Landsat 8 y 9, y guarda los mapas y una tabla con todas las fechas.

- Guarda en `RES_MULTITEMP/`, nunca en `RES_INDICES/`: un mapa ajustado no debe reemplazar ni confundirse con uno sin ajustar. Dentro, todo es igual: una carpeta por imagen y las dos tablas `lote_*`.
- No crea imágenes de color, tendencias ni pruebas estadísticas.
- Una imagen dañada no detiene a las demás y al repetir solo se hace lo que falta, como en `procesar_escenas()`.
- Devuelve lo mismo que `procesar_escenas()`: de forma invisible, una lista con `resumen` y `estado`.

## Etapa 1. Compartir las piezas de `procesar_escenas()`

Lee `R/procesar_escenas.R` y `R/lotes.R`. En esta etapa nada cambia para el usuario.

1. En `R/procesar_escenas.R`, el cuerpo que va desde `grupo <- tabla$grupo[1L]` hasta el final pasa **sin cambios de lógica** a una función interna en `R/lotes.R`:

   ```r
   procesar_tabla <- function(tabla, plan, escenas, carpeta_salida, sobrescribir, raiz = "RES_INDICES")
   ```

   `procesar_escenas()` termina llamándola. El `on.exit()` que quita carpetas vacías se va con ese cuerpo.
2. `"RES_INDICES"` está escrito fijo en cinco lugares de ese flujo. Todos deben usar `raiz`:
   - `preparar_tareas(..., raiz = "RES_INDICES")`, que además guarda en cada tarea `raiz = file.path(base, raiz, fsep = "/")`;
   - `informar_restos_de_otra_sesion()`, que toma `tarea$raiz`;
   - `calcular_y_guardar()`, dos veces: `crear_carpeta_salida()` y `preparar_carpeta_temporal_calculo()`;
   - `carpeta_del_lote(..., raiz = "RES_INDICES")`;
   - el `on.exit()`.

   `R/resultados.R` no se toca.
3. `detener_si_mezcla_sensores()`: si entre los grupos presentes hay dos o más de Landsat, agrega al final del mensaje: "Para comparar varias fechas de Landsat con Landsat 7 ajustado, usa procesar_multitemp()."

**Pruebas:** `test-procesar_escenas.R` y `test-resultados.R` pasan sin modificarlas. Agrega la del mensaje nuevo: sale con `oli` y `etm`, y no sale con `oli` y `s2_511.SAFE`.

## Etapa 2. Que los resultados digan qué se ajustó

Lee `R/guardar_resultados.R`, `texto_de_citas()` y `elementos_para_citar()` en `R/citas.R`, `R/citar_datos.R`, y en `R/lotes.R`, `columnas_resumen()`, `leer_resumen()` y `diferencias_con_lo_pedido()`.

`calcular_una_escena()` ya guarda en `meta$calculo$armonizacion` una lista con `metodo`, `armonizar_agua`, `plan` (tabla con `indice`, `forma`, `armonizado`, `motivo`) y `coeficientes` (`indice` y `banda`, solo los usados). **Todo lo de esta etapa ocurre únicamente si esa lista existe.** Si es `NULL`, la tabla, los `.aux.xml` y las citas salen idénticos a los de hoy.

1. **Tabla.** `datos_del_calculo()` agrega al final cuatro columnas:

   | Columna | Contenido |
   | --- | --- |
   | `metodo_armonizacion` | `"jensen2026"`, `"roy2016"` o `"ninguno"`: el que se pidió, también en las filas sin ajuste |
   | `armonizado` | `TRUE` o `FALSE` |
   | `coeficientes_armonizacion` | texto; `NA` si `armonizado` es `FALSE` |
   | `nota_armonizacion` | `motivo` del plan |

   Los coeficientes se escriben con 15 cifras significativas y punto decimal:
   - ajuste sobre el índice: `b0=0.00547070618493706; b1=1.22893378406394; b2=-0.319666481582431; b3=0.0575489071780453`
   - ajuste por banda, solo las bandas de ese índice: `nir: b0=0.02638073039649 b1=0.940743763294511; rojo: b0=0.00126720915025308 b1=0.938699566520972`
2. **FAI.** Si el FAI de esa escena se ajustó, `longitudes_fai_nm` lleva las de `longitudes_landsat("OLI")`, que son las que se usaron en la cuenta: `rojo=655; nir=865; swir1=1609`.
3. **`.aux.xml`.** En las capas de índice, `metadatos_capa()` agrega `ARMONIZACION`, con el método, la nota y, si se ajustó, los coeficientes. Ejemplo: `jensen2026. Los índices de agua no se armonizan.`
4. **Citas.** Si al menos un índice se ajustó, `citar_datos()` agrega el elemento `armonizacion` y el texto termina con:

   ```
   g) Ajuste de Landsat 7 hacia Landsat 8 y 9:
      <referencia>
   ```

   Referencias, tal cual (en el código, los acentos y la raya van como `\u`):
   - `jensen2026`: "Jensen, E. R., Brooks, A. C., Albano, C. M., McGwire, K. C., Morton, C., Arab, S., Crawford, C. J., & Huntington, J. L. (2026). Cross-sensor differences in Landsat Collection 2 spectral vegetation indices alter environmental inference. Environmental Research Letters, 21, 234033. https://doi.org/10.1088/1748-9326/aec6b3. Coeficientes: https://landsat-harmonization.earth (CC BY 4.0)"
   - `roy2016`: "Roy, D. P., Kovalskyy, V., Zhang, H. K., Vermote, E. F., Yan, L., Kumar, S. S., & Egorov, A. (2016). Characterization of Landsat-7 to Landsat-8 reflective wavelength and normalized difference vegetation index continuity. Remote Sensing of Environment, 185, 57–70. https://doi.org/10.1016/j.rse.2015.12.024"

   Sin índices ajustados, el elemento `armonizacion` no existe en la lista.
5. **Leer lo ya hecho.** `leer_resumen()` debe aceptar las tablas con y sin las cuatro columnas nuevas: no son obligatorias. `armonizado` se lee como lógico y las otras tres como texto.
6. **Comparar con lo pedido.** `diferencias_con_lo_pedido()`, solo si `plan$calculo$armonizacion` existe:
   - si faltan las columnas o el método guardado es otro, agrega `"metodo"` a la lista de opciones distintas;
   - si `armonizado` no coincide con lo que da `plan_armonizacion()` para esa escena, agrega `"armonizar_agua"`.

   El método se compara en todas las imágenes, también en Landsat 5 u 8: una carpeta contiene un solo método.

**Pruebas** (`tests/testthat/test-procesar_multitemp.R`), todavía sin la función exportada: usa `calcular_una_escena()` o `calcular_y_guardar()` con `armonizacion = list(metodo = "jensen2026", armonizar_agua = FALSE)`. Revisa las cuatro columnas en `etm`, `tm` y `oli`; los textos de coeficientes de arriba; las longitudes del FAI con ajuste y sin él; `ARMONIZACION` en el `.aux.xml`; la cita con Jensen, con Roy y su ausencia en `oli`; y que sin armonización los nombres de las columnas de `resultados()` sean los de siempre.

## Etapa 3. La función

Archivos nuevos: `R/procesar_multitemp.R` (la función) y `R/multitemp.R` (sus piezas internas).

**Orden.** Todo lo que depende solo de los argumentos se valida antes de abrir imágenes:

1. `metodo`, `armonizar_agua`, `meses`, opciones de `...` y los demás argumentos.
2. Polígono y búsqueda, igual que en `procesar_escenas()`.
3. `lotes`, luego `meses`, luego Sentinel-2.
4. Avisos.
5. `procesar_tabla(..., raiz = "RES_MULTITEMP")`.

No se llama a `detener_si_mezcla_sensores()`.

**Opciones de `...`:** `lotes`, `nucleos`, `excluir_aerosol`, `buffer_interno`, `min_pixeles_validos` y `min_porcentaje_valido`, con el mismo significado y valor por defecto que en `procesar_escenas()`. `nir`, `excluir_sin_clasificar`, `conservar_sombras`, `ocho_bits` y `combinacion` no se aceptan: son de Sentinel-2 o de las imágenes de color. El mensaje de error debe decir `procesar_multitemp()`, no `procesar_escenas()`, y listar las seis opciones. Reutiliza `validar_argumentos_procesar()` con `combinacion = NULL`. Con `lotes = FALSE` y varias imágenes se muestra la lista, como en `procesar_escenas()`.

**`meses`.** `NULL` usa todos. Acepta números del 1 al 12 o nombres en español, sin importar mayúsculas ni espacios; también `"setiembre"` y números escritos como texto (`"8"`). Repetidos cuentan una vez. Lo demás se detiene (`0`, `13`, `1.5`, `"feb"`, `NA`, `TRUE`, `character(0)`):

> No entendí el valor de 'meses'. Usa números del 1 al 12 o nombres completos, por ejemplo: meses = c("febrero", "marzo").

Si se pidieron meses, informa cuántas quedaron: "De 8 imágenes, 3 son de febrero y marzo." Si no queda ninguna, se detiene:

> No hay imágenes de enero. Las que hay son de junio, julio y agosto.

**`armonizar_agua`.** Solo acepta `FALSE` o `"experimental"`, escrito exactamente así.

- `TRUE` se detiene: "El ajuste de agua es un experimento y puede borrar agua de tus mapas. No se calculó nada. Si quieres probarlo de todos modos, escribe armonizar_agua = "experimental"."
- Cualquier otro valor se detiene: "No entendí el valor de 'armonizar_agua'. Déjalo en FALSE."
- `"experimental"` con `metodo = "ninguno"` se detiene: "Pediste no ajustar nada (metodo = "ninguno") y también ajustar el agua. Quita una de las dos opciones."

A `calcular_una_escena()` llega como `TRUE` o `FALSE`: `plan$calculo$armonizacion <- list(metodo = metodo, armonizar_agua = identical(armonizar_agua, "experimental"))`.

**Sentinel-2.** Se revisa después de aplicar `lotes` y `meses`. Si queda alguna, se detiene:

> Hay imágenes de Sentinel-2 y procesar_multitemp() es solo para Landsat: el ajuste entre satélites no existe para Sentinel-2. No se procesó ninguna. Para usar solo las de Landsat: lotes = c(1, 3)

Si todas son Sentinel-2, el final es "Usa procesar_escenas()."

**Avisos.** Cada uno sale una sola vez, no uno por imagen:

| Cuándo | Cómo | Texto |
| --- | --- | --- |
| Hay Landsat 7, `metodo` no es `"ninguno"` | `informar()` | "Landsat 7 se ajusta con "jensen2026" en: NDVI, GNDVI, SAVI, EVI, NDMI. Sin ajuste: NDWI, MNDWI, NDTI, FAI." Si todos se ajustan, omite la segunda parte; si ninguno se ajusta, di "Landsat 7 se calcula sin ajuste en: MVI." La lista sale de `plan_armonizacion()`. |
| Hay Landsat 4 o 5, `metodo` no es `"ninguno"` | `avisar()` | "Landsat 4 y 5 se calculan sin ajuste. Al compararlos con otros Landsat, parte de la diferencia puede venir del sensor y no del terreno." |
| `metodo = "ninguno"` y hay más de un grupo de sensores | `avisar()` | "Con metodo = "ninguno" no se ajusta ninguna imagen. Al comparar satélites distintos, parte de la diferencia puede venir del sensor y no del terreno." |
| Se ajustó al menos un índice de agua | `avisar()` | "ATENCIÓN: activaste un ajuste experimental de los índices de agua de Landsat 7. Estos coeficientes no se hicieron para agua: en una imagen real, los píxeles de agua con NDWI mayor que 0 bajaron de 54 % a 10 % (de 54 % a 1 % con "roy2016"). No uses estos mapas para medir agua ni para reportar resultados. Compáralos siempre con los que no tienen ajuste. Si encuentras una forma mejor de ajustarlos, compártela en la página del proyecto." |
| `"experimental"`, pero no hay Landsat 7 o no se pidieron índices de agua | `informar()` | "No hay índices de agua de Landsat 7 que ajustar: armonizar_agua no tuvo efecto." |
| Sin polígono y con más de una `zona` | `avisar()` | "Las imágenes son de zonas distintas (020049, 026047) y no diste un polígono: en la tabla quedan lugares diferentes. No compares esas filas entre sí." |

El aviso de zonas no detiene nada. Con polígono no sale: la zona comparada es la misma.

**Pruebas.** Las funciones de ayuda de `test-procesar_escenas.R` no se ven desde otro archivo: copia solo las que uses. Los ajustes se comparan con cuentas escritas en la prueba, con los números a la vista y tolerancia `1e-6`, porque los mapas se guardan en 32 bits:

1. `etm`, NDVI: `x` es el mapa de `procesar_escenas()`. Donde `x >= 0`, el de `procesar_multitemp()` es `0.0054707061849370575 + 1.2289337840639405*x - 0.3196664815824306*x^2 + 0.05754890717804528*x^3`; donde `x < 0`, es igual. Los `NA` coinciden.
2. `etm`, NDWI: igual al de `procesar_escenas()` por defecto y distinto con `"experimental"`.
3. `oli` y `tm`: todos los mapas iguales a los de `procesar_escenas()`.
4. `oli`, `tm` y `etm` juntos: tres filas de `estado` en `"lista"`, una tabla con todas las fechas, todo en `RES_MULTITEMP/` y nada en `RES_INDICES/` ni `RES_COMPOSICIONES/`.
5. Con la misma `carpeta_salida`, `procesar_escenas()` y `procesar_multitemp()` no se pisan.
6. Repetir da `"ya estaba"` en todas y la misma tabla. Con `metodo = "roy2016"` no se cambia nada y el mensaje dice `metodo`. Con `"experimental"`, falla solo la de Landsat 7 y el mensaje dice `armonizar_agua`.
7. Una imagen dañada (sin `SR_B4`) queda en `"error"` y las demás en `"lista"`.
8. `meses`: cada forma aceptada y cada rechazada de arriba, y el mes sin imágenes.
9. Sentinel-2: se detiene con `oli` y `s2_511.SAFE`; sigue si `meses` o `lotes` la dejan fuera.
10. Cada aviso de la tabla: cuándo sale, cuándo no y que sale una vez.
11. Zonas: dos zonas sin polígono avisan y calculan las dos; con polígono no hay aviso; una sola zona sin polígono, tampoco.
12. Los errores de argumentos salen antes de crear carpetas.
13. Con `nucleos = 2`, la tabla es igual a la de `nucleos = 1`. Usa el mismo `skip` que la prueba equivalente de `procesar_escenas()`.

## Etapa 4. Ayuda, documentos y `check()`

**Ayuda**, en español y para quien no programa. Además de los argumentos, debe decir:

- Conviene usar un polígono: los promedios salen solo de tu área, tarda menos y ocupa menos disco. Sin polígono compara la imagen completa.
- Conviene elegir los mismos meses de cada año, para no confundir la época con un cambio.
- Qué índices se ajustan, cuáles no y por qué; que Landsat 4 y 5 no se ajustan y que 8 y 9 son la referencia.
- **Límites.** Los coeficientes de Jensen et al. (2026) se obtuvieron en Estados Unidos con imágenes de abril a octubre de 2013 a 2021. Landsat 7 terminó su misión normal en abril de 2022: sus imágenes posteriores se ajustan igual, con menos respaldo. El ajuste reduce la diferencia promedio, no corrige cada píxel: en NDVI el error bajó de 0.060 a 0.048. Los de Roy et al. (2016) son anteriores a la Collection 2.
- **Sobre agua**, GNDVI, SAVI y NDMI ajustados no sirven: el ajuste por banda es para tierra.
- `armonizar_agua`: qué es, por qué está apagado y qué pasa al activarlo.
- Dónde queda todo y qué dicen las cuatro columnas nuevas.
- No calcula tendencias ni pruebas estadísticas.

Los ejemplos van en `\dontrun{}`: una carpeta con polígono y dos meses, y uno con `metodo = "roy2016"`. En `procesar_escenas()`, agrega `[procesar_multitemp()]` a `@seealso` y a "Un solo tipo de sensor a la vez", y en `citar_datos()`, el elemento `armonizacion` a `@return`.

**Documentos:** `NEWS.md` y la lista de `README.md`. El resumen lo actualiza Claude.

**Al final:** `devtools::document()`, `devtools::test()` y `devtools::check()`, con 0 errores y 0 advertencias. No abras el pull request: lo abre Claude después de revisar.

## Para que no se atoren

- `calcular_y_guardar()` pasa `plan$calculo` completo a `calcular_una_escena()`: basta con agregarle `armonizacion`; no hace falta otro camino.
- `leer_escenas()` y `calcular_indices()` devuelven una lista de escenas: la primera es `[[1L]]`.
- `unlist(columnas_resumen())` se usa para exigir columnas en `leer_resumen()`. Si agregas ahí las nuevas sin separarlas, las tablas de `procesar_escenas()` dejan de leerse y todo se vuelve a calcular.
- `armonizado` puede ser todo `FALSE` y `coeficientes_armonizacion` todo `NA`: al leer el CSV deben seguir siendo lógico y texto, o la tabla repetida no será igual.
- `indices = "MVI"` no ajusta nada en Landsat 7: el mensaje es "Landsat 7 se calcula sin ajuste en: MVI."
- `indices` puede traer NDRE o NDCI, que en Landsat no existen. Quítalos antes de llamar a `plan_armonizacion()`, que se detiene con ellos; si no queda ninguno, no des el mensaje de Landsat 7; el mensaje sobre ellos ya lo da `informar_alcance_indices()`.
- `etm` es una imagen casi uniforme, sin nubes ni negativos: sirve para comparar cuentas, no para probar máscaras.
- Para otra fecha u otra zona, copia un fixture en una carpeta temporal y cambia la fecha (`20180720` y `2018-07-20`) o la zona (`026047` y `WRS_PATH`) en los nombres y en el `_MTL.txt`. No agregues fixtures al repositorio.
- Corre las pruebas con acentos activos (`LC_ALL=C.UTF-8` o el idioma normal del sistema). Sin eso, fallan varias que están bien.
- Si el `check()` cambia `DESCRIPTION` o `man/Respectrales-package.Rd` sin que lo hayas pedido, regrésalos a como estaban.

## Al terminar

Entrega los archivos creados o cambiados, el resumen de las pruebas y del `check()` copiado tal cual, y las dudas o puntos que no se cumplieron.
