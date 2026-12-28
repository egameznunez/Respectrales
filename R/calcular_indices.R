#' Calcular índices espectrales con máscara de calidad y estado por píxel
#'
#' Calcula índices espectrales de vegetación, agua y manglares sobre una o
#' varias escenas abiertas con [leer_escenas()], leyendo y escribiendo por
#' bloques sin cargar las imágenes completas en memoria. Junto con cada índice
#' genera un ráster `estado` que explica por qué se aceptó o excluyó cada píxel,
#' una capa `REFL_NEGATIVA` con las bandas que presentaron reflectancia negativa
#' y una tabla `conteo` con el número de píxeles en cada código.
#'
#' **¿Qué índices existen y cómo elegirlos?** Consulta `indices()` para ver la
#' tabla completa con fórmulas, bandas y referencias. Un índice espectral es un
#' **indicador relativo**, no una medición directa en unidades físicas:
#' - Con `indices = "todos"` (por defecto) se calculan los índices de
#'   **vegetación** (`NDVI`, `GNDVI`, `SAVI`, `EVI`, `NDMI`, y `NDRE` en
#'   Sentinel-2) y de **agua** (`NDWI`, `MNDWI`, `NDTI`, `FAI`, y `NDCI` en
#'   Sentinel-2), **sin incluir manglares**.
#' - Para **agua** (`indices = "agua"`), se incluye también `NDVI`.
#' - Los índices de **manglares** (`"manglares"`, `"MMRI"` o `"MVI"`) se piden
#'   de forma explícita por familia o por nombre. Recuerda que resaltan el
#'   manglar frente a otra vegetación, suelo y agua, pero **no hacen un mapa de
#'   manglar por sí solos** (revisa siempre con datos de campo o cartografía):
#'   usa de preferencia imágenes en **bajamar** (en pleamar baja la exactitud,
#'   sobre todo la de `MVI`), aplica un **polígono de la zona costera** (tierra
#'   adentro dan falsos positivos), ten en cuenta que `MVI` confunde palma,
#'   cultivos de riego y estanques, y que el mejor índice cambia según el sitio.
#'   En Sentinel-2 se calculan siempre a 20 m con `B8A`, aunque `nir = "B08"`.
#'
#' **¿Qué significa cada código de `estado`?** A cada píxel se le asigna un solo
#' código, el primero que se cumpla en este orden:
#' - `0`: fuera del polígono (el centro del píxel cae fuera de la zona).
#' - `11`: sin dato en alguna banda del índice o en las capas de calidad
#'   (`QA_PIXEL` bit 0 o ausente, `QA_RADSAT` ausente, o `SCL` 0 o ausente).
#' - `12`: nube, nube dilatada, sombra, nieve o cirro (`QA_PIXEL` bits 1, 3, 4 y
#'   5, más el bit 2 de cirro en Landsat 8/9; en Sentinel-2, `SCL` 3, 8, 9, 10 y
#'   11, y también `SCL` 2 salvo `conservar_sombras = TRUE`).
#' - `13`: píxel saturado o defectuoso (`QA_RADSAT` en las bandas que usa ese
#'   índice más oclusión de terreno o píxel perdido; `SCL` 1 en Sentinel-2).
#' - `14`: aerosol alto, únicamente cuando `excluir_aerosol = TRUE` (`SR_QA_AEROSOL`
#'   bits 6 y 7 encendidos en Landsat 8/9; opacidad > 0.3 en Landsat 4/5/7;
#'   `AOT` > 0.3 en Sentinel-2).
#' - `15`: píxel sin clasificar (`SCL` 7 en Sentinel-2), únicamente cuando
#'   `excluir_sin_clasificar = TRUE`.
#' - `21`: reflectancia mayor que `1` en alguna banda del índice.
#' - `22`: denominador casi cero (menor que `0.005`, o ambas bandas negativas en
#'   `SAVI`).
#' - `23`: valor de `EVI` fuera del intervalo `[-1, 1]`.
#' - `2`: píxel **válido** con alguna banda negativa ajustada a `0` (índices
#'   normalizados, `SAVI`, `MMRI` y `MVI`).
#' - `3`: píxel **válido** con alguna banda negativa conservada sin ajustar
#'   (`FAI` y `EVI`).
#' - `1`: píxel **válido** sin reflectancias negativas.
#'
#' El ráster del índice tiene valor numérico únicamente donde `estado` es `1`,
#' `2` o `3`; en todos los demás códigos queda sin dato (`NA`).
#'
#' **Resultados temporales (no usar `saveRDS()`).** Los mapas generados por
#' `calcular_indices()` se escriben en archivos GeoTIFF temporales para cuidar
#' la memoria RAM y **se pierden automáticamente al cerrar R**. Con
#' `carpeta_temporal = NULL` (por defecto) se usa la carpeta temporal de la
#' sesión de R; si trabajas con escenas grandes (por ejemplo Sentinel-2 sin
#' recortar) y tu disco principal tiene poco espacio, puedes indicar otra
#' ubicación en `carpeta_temporal` (por ejemplo un disco externo), donde se
#' creará una subcarpeta corta `t_XXXX` que también se borra sola al cerrar R
#' sin tocar ningún otro archivo tuyo. No guardes el objeto devuelto con
#' `saveRDS()`: en otra sesión de R los enlaces a los archivos temporales dejan
#' de existir y habrá que volver a llamar a [leer_escenas()] y
#' `calcular_indices()`.
#'
#' @param escenas Resultado de [leer_escenas()]: el objeto completo (`todas`),
#'   un subconjunto con corchetes simples (`todas[1:3]`) o una sola escena
#'   (`todas[[1]]`). Pasar una ruta de texto o la tabla de [buscar_escenas()]
#'   detiene la ejecución e indica usar antes [leer_escenas()].
#' @param indices Índices a calcular. Por defecto es `"todos"` (vegetación y
#'   agua, **sin manglares**). Acepta `"todos"`, nombres de familia
#'   (`"vegetacion"`, `"agua"`, `"manglares"`), nombres individuales (`"NDVI"`,
#'   `"MNDWI"`, `"MMRI"`, etc.) o cualquier combinación en un vector, sin
#'   distinguir mayúsculas ni acentos. Los repetidos se eliminan y el resultado
#'   respeta el orden de [indices()].
#' @param nir Banda del infrarrojo cercano para los índices de 10 m en
#'   Sentinel-2: `"B08"` (por defecto, salen a 10 m) o `"B8A"` (todos los
#'   índices de 10 m, incluido `NDTI`, se calculan a 20 m con las bandas de
#'   20 m del producto para que todas las capas compartan resolución). En
#'   Landsat no cambia el cálculo.
#' @param excluir_aerosol Valor lógico. Por defecto es `FALSE`. Con `TRUE`
#'   excluye con código `14` los píxeles con aerosol alto. Si un píxel no tiene
#'   dato de aerosol se conserva; si la escena no incluye capa de aerosol,
#'   emite una advertencia y calcula sin ese filtro.
#' @param excluir_sin_clasificar Valor lógico. Por defecto es `FALSE`. Con
#'   `TRUE` excluye con código `15` la clase `7` (*sin clasificar*) de la capa
#'   `SCL` en Sentinel-2.
#' @param conservar_sombras Valor lógico. Por defecto es `FALSE`. Con `TRUE`
#'   conserva la clase `2` (*áreas oscuras / sombras topográficas*) de `SCL` en
#'   Sentinel-2. La clase `3` (*sombra de nube*) se excluye siempre.
#' @param carpeta_temporal Ruta opcional a una carpeta donde guardar los
#'   archivos GeoTIFF temporales del cálculo. Por defecto es `NULL` (usa la
#'   carpeta temporal de R). Si se indica una ruta, se crea si no existe y
#'   dentro de ella se genera una subcarpeta corta `t_XXXX` para todos los
#'   archivos temporales (incluida la máscara del polígono), la cual se borra
#'   automáticamente al cerrar R con `q()` sin modificar ningún otro archivo de
#'   esa carpeta. Si cierras la ventana de R directamente o se apaga el equipo,
#'   `t_XXXX` puede quedarse; la próxima vez que uses la misma carpeta se te
#'   informará para que la borres.
#'
#' @return Una lista de clase `"indices_calculados"` (siempre lista, nombrada
#'   con el identificador `meta$escena` de cada escena), cuyos elementos son
#'   listas de clase `"indices_escena"` con:
#'   - `indices`: lista con `r30` en Landsat, o con `r10` y/o `r20` en
#'     Sentinel-2 (solo las resoluciones con índices calculados). Cada elemento
#'     es un `SpatRaster` en disco con una capa por índice.
#'   - `estado`: misma estructura y mismos nombres de capa que `indices`, con
#'     los códigos enteros de estado (`0`, `1`..`3`, `11`..`15`, `21`..`23`).
#'   - `negativa`: misma lista de resoluciones, con una capa `REFL_NEGATIVA` que
#'     suma los bits de las bandas con reflectancia negativa entre las bandas
#'     usadas en esa resolución (`azul = 1`, `verde = 2`, `rojo = 4`,
#'     `nir / nir_estrecho = 8`, `swir1 = 16`, `borde_rojo = 32`).
#'   - `conteo`: `data.frame` con `resolucion` (`10L`, `20L` o `30L`), `indice`,
#'     `codigo` y `pixeles`, incluyendo los doce códigos para cada índice aunque
#'     tengan `0` píxeles.
#'   - `calidad`, `saturacion`, `aerosol`, `poligono`: los mismos objetos de la
#'     escena de entrada, sin cambios.
#'   - `meta`: los metadatos de la escena más `calculo` (lista con `indices`
#'     calculados en esa escena, `nir`, `excluir_aerosol`,
#'     `excluir_sin_clasificar`, `conservar_sombras`, `denominador_minimo`,
#'     `l_savi`, `resolucion` por índice y `bandas` usadas por índice).
#'
#' @seealso [indices()] para consultar el catálogo de índices y [leer_escenas()]
#'   para abrir las imágenes antes de calcular.
#'
#' @export
#'
#' @examples
#' # Imágenes de ejemplo que vienen con el paquete
#' carpeta <- system.file("ejemplos", package = "Respectrales")
#' tabla <- buscar_escenas(carpeta)
#' esc <- leer_escenas(tabla[tabla$mision == "L9", ])
#'
#' # Dos índices de una Landsat 9
#' res <- calcular_indices(esc, c("NDVI", "MNDWI"))
#' res
#' terra::plot(res[[1]]$indices$r30)
#'
#' # Por qué se excluyó cada píxel: 1 es válido y 12 es nube o sombra
#' terra::plot(res[[1]]$estado$r30$NDVI, type = "classes")
#' subset(res[[1]]$conteo, indice == "NDVI" & pixeles > 0)
#'
#' \dontrun{
#' # Con tus imágenes, recortadas a tu zona de estudio
#' zona <- leer_poligono("C:/proyecto/area_estudio.gpkg")
#' esc <- leer_escenas("C:/imagenes", poligono = zona)
#' calcular_indices(esc)
#'
#' # Manglares a 20 m en Sentinel-2, sin píxeles con aerosol alto
#' calcular_indices(
#'   esc,
#'   indices = c("NDVI", "MNDWI", "MMRI", "MVI"),
#'   nir = "B8A",
#'   excluir_aerosol = TRUE
#' )
#' }
calcular_indices <- function(escenas, indices = "todos", nir = "B08",
                             excluir_aerosol = FALSE,
                             excluir_sin_clasificar = FALSE,
                             conservar_sombras = FALSE,
                             carpeta_temporal = NULL) {
  if (missing(escenas)) {
    detener_argumento_obligatorio(
      funcion   = "calcular_indices",
      que_falta = "Falta indicar 'escenas' (el resultado devuelto por leer_escenas()).",
      ejemplo   = "calcular_indices(mis_escenas)"
    )
  }

  ejecutar_calcular_indices(
    escenas                = escenas,
    indices                = indices,
    nir                    = nir,
    excluir_aerosol        = excluir_aerosol,
    excluir_sin_clasificar = excluir_sin_clasificar,
    conservar_sombras      = conservar_sombras,
    carpeta_temporal       = carpeta_temporal,
    max_filas_bloque       = 64L
  )
}

# Registro en el espacio de nombres del paquete para mantener vivos los tokens
# de reg.finalizer(..., onexit = TRUE) durante toda la sesion de R (evitando que
# gc() borre t_XXXX mientras el usuario sigue trabajando) y ejecutar la limpieza
# unicamente al cerrar R.
.registro_carpetas_temporales <- new.env(parent = emptyenv())

#' Generar cuatro dígitos hexadecimales sin alterar `.Random.seed`
#'
#' @param intento Entero de reintento.
#' @return Cadena de 4 caracteres en `[0-9a-f]`.
#' @noRd
generar_hex4_temporal <- function(intento = 1L) {
  crudo <- tolower(basename(tempfile(pattern = "", tmpdir = "")))
  solo_hex <- gsub("[^0-9a-f]", "", crudo)
  if (nchar(solo_hex) >= 4L) {
    despl <- (as.integer(intento) - 1L) %% (nchar(solo_hex) - 3L)
    ini <- despl + 1L
    return(substr(solo_hex, ini, ini + 3L))
  }
  sprintf("%04x", as.integer((as.numeric(Sys.time()) * 1000 + intento) %% 65536))
}

#' Informar de carpetas `t_XXXX` que quedaron de otra sesión de R
#'
#' R solo borra `t_XXXX` si se cierra con normalidad; si se cierra la ventana o
#' se apaga el equipo, la carpeta se queda. Aquí no se borra nada, porque podría
#' pertenecer a otra sesión de R que sigue abierta. Solo se reconocen carpetas
#' que contienen únicamente archivos creados por [calcular_indices()].
#'
#' @param base Ruta normalizada de la carpeta indicada por el usuario.
#' @param patron Expresión que deben cumplir todos los archivos de `t_XXXX` para
#'   reconocerla como propia del paquete.
#' @return `NULL` de forma invisible.
#' @noRd
avisar_temporales_olvidados <- function(base,
                                        patron = "^resp_(ind|est|neg|masc)_[0-9]+m_.*\\.tif$") {
  dirs <- list.files(base, pattern = "^t_[0-9a-f]{4}$", full.names = TRUE)
  dirs <- dirs[dir.exists(dirs)]
  propias <- ls(.registro_carpetas_temporales, all.names = TRUE)
  dirs <- dirs[!normalizePath(dirs, winslash = "/", mustWork = FALSE) %in% propias]

  bytes <- vapply(dirs, function(d) {
    f <- list.files(d, all.files = TRUE, no.. = TRUE, full.names = TRUE)
    if (length(f) == 0L ||
        !all(grepl(patron, basename(f)))) {
      return(NA_real_)
    }
    sum(file.size(f), na.rm = TRUE)
  }, numeric(1))
  dirs <- dirs[!is.na(bytes)]
  bytes <- bytes[!is.na(bytes)]

  if (length(dirs) > 0L) {
    informar(
      "En ", base, " hay archivos temporales de otra sesi\u00f3n de R: ",
      paste(basename(dirs), collapse = ", "),
      " (", format(round(sum(bytes) / 1e6, 1), nsmall = 1), " MB). ",
      "Si no tienes otra ventana de R calculando, puedes borrarlos."
    )
  }
  invisible(NULL)
}

#' Validar `carpeta_temporal`, crear la subcarpeta corta `t_XXXX` y registrar su borrado al salir de R
#'
#' Basado en `crear_temporal_corto()` de los scripts de referencia (sin usar
#' `/dev/shm`). Verifica escritura real y registra un finalizador con
#' `onexit = TRUE` que elimina exclusivamente `t_XXXX` al terminar la sesión de R.
#'
#' @param carpeta_temporal `NULL` o ruta de texto entregada por el usuario.
#' @param avisar Con `FALSE` no informa de carpetas `t_XXXX` de otras sesiones.
#' @return Lista con `dir_trabajo` (ruta donde escribir temporales), `es_propia`
#'   (`TRUE` si se creó `t_XXXX`), `dir_propia` (`NULL` o ruta de `t_XXXX`) y
#'   `token` (entorno registrado en `.registro_carpetas_temporales` o `NULL`).
#' @noRd
preparar_carpeta_temporal_calculo <- function(carpeta_temporal, avisar = TRUE) {
  if (is.null(carpeta_temporal)) {
    return(list(
      dir_trabajo = gsub("\\\\", "/", tempdir()),
      es_propia   = FALSE,
      dir_propia  = NULL,
      token       = NULL
    ))
  }

  if (!is.character(carpeta_temporal) || length(carpeta_temporal) != 1L ||
      is.na(carpeta_temporal) || !nzchar(trimws(carpeta_temporal))) {
    detener(
      "El argumento 'carpeta_temporal' debe ser NULL o la ruta de una sola carpeta.",
      "Deja carpeta_temporal = NULL o indica una ruta de carpeta v\u00e1lida, por ejemplo \"D:/temporales\"."
    )
  }

  ruta_cruda <- trimws(carpeta_temporal)
  if (file.exists(ruta_cruda) && !dir.exists(ruta_cruda)) {
    detener(
      paste0(
        "La ruta indicada en 'carpeta_temporal' es un archivo, no una carpeta: ",
        ruta_cruda, "."
      ),
      "Indica la ruta de una carpeta donde se puedan guardar archivos temporales."
    )
  }

  if (!dir.exists(ruta_cruda)) {
    ok_crear <- tryCatch(
      dir.create(ruta_cruda, recursive = TRUE, showWarnings = FALSE),
      warning = function(w) FALSE,
      error   = function(e) FALSE
    )
    if (!isTRUE(ok_crear) && !dir.exists(ruta_cruda)) {
      detener(
        paste0("No se pudo crear la carpeta indicada en 'carpeta_temporal': ", ruta_cruda, "."),
        "Verifica que la unidad o carpeta padre exista y tengas permisos de escritura, o elige otra ruta."
      )
    }
  }

  base_norm <- normalizePath(ruta_cruda, winslash = "/", mustWork = TRUE)
  if (avisar) avisar_temporales_olvidados(base_norm)

  dir_creada <- NULL
  for (intento in seq_len(200L)) {
    suf <- generar_hex4_temporal(intento)
    cand <- file.path(base_norm, paste0("t_", suf), fsep = "/")
    if (!file.exists(cand) && !dir.exists(cand)) {
      ok_sub <- tryCatch(
        dir.create(cand, recursive = FALSE, showWarnings = FALSE),
        warning = function(w) FALSE,
        error   = function(e) FALSE
      )
      if (isTRUE(ok_sub) && dir.exists(cand)) {
        dir_creada <- normalizePath(cand, winslash = "/", mustWork = TRUE)
        break
      }
    }
  }

  if (is.null(dir_creada)) {
    detener(
      paste0("No se pudo crear la subcarpeta temporal dentro de: ", base_norm, "."),
      "Verifica que tengas permisos de escritura y espacio libre en el disco, o indica otra carpeta."
    )
  }

  f_prueba <- file.path(dir_creada, ".prueba_escritura", fsep = "/")
  ok_escr <- tryCatch({
    con <- file(f_prueba, open = "wb")
    writeBin(as.raw(1L), con)
    close(con)
    TRUE
  }, warning = function(w) {
    try(close(con), silent = TRUE)
    FALSE
  }, error = function(e) {
    FALSE
  })
  unlink(f_prueba, force = TRUE)

  if (!isTRUE(ok_escr)) {
    unlink(dir_creada, recursive = TRUE, force = TRUE)
    detener(
      paste0("No se puede escribir en la carpeta temporal: ", base_norm, "."),
      "Revisa los permisos de escritura y el espacio disponible, o elige otra ruta en 'carpeta_temporal'."
    )
  }

  # Registrar el finalizador ANTES de crear cualquier SpatRaster en dir_creada:
  # R ejecuta los finalizadores de salida en orden LIFO, por lo que al cerrar R
  # primero se destruyen los punteros C++ de terra (liberando bloqueos en Windows)
  # y despues se borra exclusivamente t_XXXX.
  tok <- new.env(parent = emptyenv())
  tok$dir <- dir_creada
  .registro_carpetas_temporales[[dir_creada]] <- tok
  reg.finalizer(
    tok,
    function(e) {
      d <- e$dir
      if (is.character(d) && length(d) == 1L && !is.na(d) && nzchar(d) && dir.exists(d)) {
        unlink(d, recursive = TRUE, force = TRUE)
      }
    },
    onexit = TRUE
  )

  list(
    dir_trabajo = dir_creada,
    es_propia   = TRUE,
    dir_propia  = dir_creada,
    token       = tok
  )
}

#' Mostrar un resumen compacto de un objeto de clase `indices_calculados`
#'
#' Imprime una línea por escena con número, fecha, misión y zona, seguida de una
#' línea por índice con su resolución y el porcentaje de píxeles válidos dentro
#' del polígono, y cierra con un ejemplo `terra::plot(...)` que existe en el
#' resultado. Si el objeto proviene de otra sesión de R (`readRDS()`), evita el
#' error técnico de puntero nulo y orienta al usuario en español.
#'
#' @param x Objeto de clase `"indices_calculados"` devuelto por
#'   [calcular_indices()].
#' @param ... Argumentos adicionales (sin uso, por compatibilidad con
#'   [base::print()]).
#'
#' @return Devuelve `x` de forma invisible.
#' @export
print.indices_calculados <- function(x, ...) {
  n <- length(x)
  if (n == 0L) {
    cat("0 escenas con \u00edndices calculados.\n")
    return(invisible(x))
  }

  etiqueta <- if (n == 1L) {
    "1 escena con \u00edndices calculados"
  } else {
    paste0(n, " escenas con \u00edndices calculados")
  }
  cat(etiqueta, ":\n", sep = "")

  otra_sesion <- FALSE

  for (i in seq_len(n)) {
    esc <- x[[i]]
    m <- esc$meta
    fecha_txt <- if (!is.null(m$fecha) && inherits(m$fecha, "Date") && !is.na(m$fecha)) {
      format(m$fecha, "%Y-%m-%d")
    } else if (!is.null(m$fecha)) {
      as.character(m$fecha)
    } else {
      "sin fecha"
    }
    mision_txt <- if (!is.null(m$mision) && !is.na(m$mision) && nzchar(m$mision)) {
      as.character(m$mision)
    } else {
      "sin misi\u00f3n"
    }
    zona_txt <- if (is.null(m$zona) || is.na(m$zona) || !nzchar(m$zona)) {
      "sin zona"
    } else {
      as.character(m$zona)
    }

    cat(
      sprintf("  [%d] %s | %s | %s\n", i, fecha_txt, mision_txt, zona_txt),
      sep = ""
    )

    if (is.list(esc$indices)) {
      for (r_obj in esc$indices) {
        if (puntero_terra_otra_sesion(r_obj)) {
          otra_sesion <- TRUE
        }
      }
    }

    ct <- esc$conteo
    if (is.data.frame(ct) && nrow(ct) > 0L) {
      pares <- unique(ct[, c("resolucion", "indice"), drop = FALSE])
      idx_orden <- m$calculo$indices
      if (is.character(idx_orden) && length(idx_orden) > 0L) {
        pos_ord <- match(pares$indice, idx_orden)
        if (!anyNA(pos_ord)) {
          pares <- pares[order(pos_ord), , drop = FALSE]
        }
      }
      for (k in seq_len(nrow(pares))) {
        res_k <- pares$resolucion[k]
        nm_k <- pares$indice[k]
        sub_k <- ct[ct$resolucion == res_k & ct$indice == nm_k, , drop = FALSE]
        dentro_k <- sum(as.numeric(sub_k$pixeles[sub_k$codigo != 0L]))
        validos_k <- sum(as.numeric(sub_k$pixeles[sub_k$codigo %in% c(1L, 2L, 3L)]))
        if (dentro_k > 0) {
          pct_k <- 100 * validos_k / dentro_k
          cat(
            sprintf("      %s (%d m): %.1f %% v\u00e1lido\n", nm_k, as.integer(res_k), pct_k),
            sep = ""
          )
        } else {
          cat(
            sprintf("      %s (%d m): 0.0 %% v\u00e1lido (0 p\u00edxeles en el pol\u00edgono)\n", nm_k, as.integer(res_k)),
            sep = ""
          )
        }
      }
    }
  }

  if (otra_sesion) {
    cat(
      "Nota: estos resultados son de otra sesi\u00f3n de R; vuelve a abrir las escenas con leer_escenas() y ejecuta calcular_indices().\n",
      sep = ""
    )
    return(invisible(x))
  }

  primera <- x[[1L]]
  rk_disp <- names(primera$indices)
  if (length(rk_disp) > 0L) {
    rk1 <- rk_disp[1L]
    r_prim <- primera$indices[[rk1]]
    nm1 <- tryCatch(names(r_prim)[1L], error = function(e) NULL)
    if (is.null(nm1) || is.na(nm1) || !nzchar(nm1)) {
      nm1 <- primera$meta$calculo$indices[1L]
    }
    if (!is.null(nm1) && !is.na(nm1) && nzchar(nm1)) {
      cat(
        sprintf("Para ver un mapa: terra::plot(res[[1]]$indices$%s$%s)\n", rk1, nm1),
        "(cambia \"res\" por el nombre que le diste a tu resultado)\n",
        sep = ""
      )
    }
  }

  invisible(x)
}

#' Extraer un subconjunto de resultados conservando la clase `indices_calculados`
#'
#' Permite seleccionar una o varias escenas calculadas con corchetes simples
#' (por ejemplo `res[1]`, `res[1:3]` o `res["escena"]`) manteniendo la clase
#' `"indices_calculados"` y su impresión resumida.
#'
#' @param x Objeto de clase `"indices_calculados"` devuelto por
#'   [calcular_indices()].
#' @param i Índices enteros, lógicos o nombres de las escenas a extraer.
#'
#' @return Un objeto de clase `"indices_calculados"` con los elementos
#'   seleccionados.
#' @export
`[.indices_calculados` <- function(x, i) {
  if (missing(i)) {
    return(x)
  }
  sub <- unclass(x)[i]
  if (all(vapply(sub, inherits, logical(1), what = "indices_escena"))) {
    structure(sub, class = "indices_calculados")
  } else {
    sub
  }
}

#' Detectar si un `SpatRaster` o `SpatVector` proviene de otra sesión de R
#'
#' Al guardar con `saveRDS()` o restaurar una sesión, el puntero externo C++ de
#' `terra` queda nulo y cualquier operación lanza `"NULL value passed as symbol
#' address"`. Esta función lo detecta sin dejar escapar el error técnico.
#'
#' @param obj Objeto a verificar (`SpatRaster`, `SpatVector` o `NULL`).
#' @return `TRUE` si el puntero externo está invalidado; `FALSE` en caso
#'   contrario.
#' @noRd
puntero_terra_otra_sesion <- function(obj) {
  if (is.null(obj)) {
    return(FALSE)
  }
  if (inherits(obj, "SpatRaster")) {
    ok <- tryCatch({
      terra::nlyr(obj)
      TRUE
    }, error = function(e) FALSE)
    return(!isTRUE(ok))
  }
  if (inherits(obj, "SpatVector")) {
    ok <- tryCatch({
      terra::nrow(obj)
      TRUE
    }, error = function(e) FALSE)
    return(!isTRUE(ok))
  }
  FALSE
}

#' Verificar si una escena abierta contiene objetos `terra` de otra sesión
#'
#' @param esc Objeto de clase `"escena"`.
#' @return `TRUE` si algún componente tiene puntero nulo; `FALSE` si está vivo.
#' @noRd
escena_es_otra_sesion <- function(esc) {
  objs <- c(
    if (is.list(esc$refl)) unname(esc$refl) else list(),
    list(esc$calidad, esc$saturacion, esc$aerosol, esc$poligono)
  )
  any(vapply(objs, puntero_terra_otra_sesion, logical(1)))
}

#' Validar y normalizar el argumento `escenas` de `calcular_indices()` y `combinar_bandas()`
#'
#' @param escenas Entrada entregada por el usuario.
#' @param funcion Nombre de la función exportada, para los mensajes.
#' @return Lista de objetos `"escena"` únicos (sin duplicados por `meta$escena`).
#' @noRd
validar_escenas_calculo <- function(escenas, funcion = "calcular_indices()") {
  if (is.null(escenas)) {
    detener(
      "El argumento 'escenas' no puede ser NULL.",
      paste0("Primero abre las im\u00e1genes con leer_escenas() y pasa ese resultado a ", funcion, ".")
    )
  }

  if (is.character(escenas)) {
    detener(
      paste0("Pasaste una ruta o texto en 'escenas', pero ", funcion, " necesita escenas ya abiertas."),
      paste0("Primero abre las im\u00e1genes con leer_escenas() y luego pasa ese resultado a ", funcion, ".")
    )
  }

  if (is.data.frame(escenas)) {
    detener(
      paste0("Pasaste una tabla (como la de buscar_escenas()) en 'escenas', pero ", funcion, " necesita escenas ya abiertas."),
      paste0("Primero pasa la tabla por leer_escenas() y luego usa ", funcion, ".")
    )
  }

  if (inherits(escenas, "escena")) {
    lista <- list(escenas)
  } else if (is.list(escenas)) {
    if (length(escenas) == 0L) {
      detener(
        "La lista entregada en 'escenas' est\u00e1 vac\u00eda.",
        paste0("Abre al menos una escena con leer_escenas() antes de llamar a ", funcion, ".")
      )
    }
    son_escena <- vapply(escenas, inherits, logical(1), what = "escena")
    if (!all(son_escena)) {
      detener(
        "Todos los elementos de 'escenas' deben provenir de leer_escenas().",
        paste0("Abre las im\u00e1genes con leer_escenas() antes de llamar a ", funcion, ".")
      )
    }
    lista <- unclass(escenas)
  } else {
    detener(
      "No entend\u00ed el objeto entregado en 'escenas'.",
      paste0("Primero abre las im\u00e1genes con leer_escenas() y pasa su resultado a ", funcion, ".")
    )
  }

  for (esc in lista) {
    if (!is.list(esc) || !is.list(esc$meta) || !is.list(esc$refl)) {
      detener(
        "Uno de los elementos de 'escenas' est\u00e1 incompleto o no tiene el formato de leer_escenas().",
        "Vuelve a abrir las im\u00e1genes con leer_escenas()."
      )
    }
    if (escena_es_otra_sesion(esc)) {
      detener(
        "Esas escenas son de otra sesi\u00f3n de R (por ejemplo, cargadas con readRDS() o desde una sesi\u00f3n restaurada).",
        "Vuelve a abrirlas con leer_escenas()."
      )
    }
  }

  ids <- vapply(lista, function(esc) {
    id <- esc$meta$escena
    if (!is.character(id) || length(id) != 1L || is.na(id) || !nzchar(trimws(id))) {
      detener(
        "Una escena no tiene identificador meta$escena v\u00e1lido.",
        "Vuelve a abrir las im\u00e1genes con leer_escenas()."
      )
    }
    trimws(id)
  }, character(1))

  duplicadas <- duplicated(ids)
  if (any(duplicadas)) {
    for (id_dup in unique(ids[duplicadas])) {
      informar(
        "La escena ", id_dup,
        " viene repetida en 'escenas'; se calcula una sola vez."
      )
    }
    lista <- lista[!duplicadas]
    ids <- ids[!duplicadas]
  }

  names(lista) <- ids
  lista
}

#' Validar y resolver los argumentos de selección y máscaras de `calcular_indices()`
#'
#' @return Lista con `seleccionados` (orden del catálogo), `pedidos_nombre`,
#'   `nir`, `excluir_aerosol`, `excluir_sin_clasificar` y `conservar_sombras`.
#' @noRd
validar_argumentos_calculo <- function(indices, nir, excluir_aerosol,
                                       excluir_sin_clasificar,
                                       conservar_sombras, cat) {
  if (is.list(indices) && length(indices) > 0L &&
      all(vapply(indices, function(x) is.character(x) && length(x) == 1L, logical(1)))) {
    indices <- unlist(indices, use.names = FALSE)
  }

  if (!is.character(indices) || length(indices) == 0L ||
      anyNA(indices) || any(!nzchar(trimws(indices)))) {
    detener(
      "El argumento 'indices' debe ser un vector de texto con al menos un \u00edndice o familia.",
      "Usa \"todos\", una familia (\"vegetacion\", \"agua\", \"manglares\") o nombres como \"NDVI\". Consulta indices()."
    )
  }

  claves <- normalizar_texto_clave(indices)
  nombres_cat <- names(cat)
  mapa_nombres <- stats::setNames(nombres_cat, tolower(nombres_cat))
  grupos_validos <- c("todos", "vegetacion", "agua", "manglares")

  desconocidos <- character(0)
  acumulados <- character(0)
  pedidos_nombre <- character(0)

  for (i in seq_along(claves)) {
    cl <- claves[i]
    if (cl %in% grupos_validos) {
      acumulados <- c(acumulados, indices_por_grupo(cl, cat = cat))
    } else if (cl %in% names(mapa_nombres)) {
      nm_real <- unname(mapa_nombres[[cl]])
      acumulados <- c(acumulados, nm_real)
      pedidos_nombre <- c(pedidos_nombre, nm_real)
    } else {
      desconocidos <- c(desconocidos, trimws(indices[i]))
    }
  }

  if (length(desconocidos) > 0L) {
    desc_unicos <- unique(desconocidos)
    disp_txt <- paste(nombres_cat, collapse = ", ")
    pref_desc <- if (length(desc_unicos) == 1L) {
      "No existe el \u00edndice o familia: "
    } else {
      "No existen los \u00edndices o familias: "
    }
    detener(
      paste0(
        pref_desc,
        paste(paste0("\"", desc_unicos, "\""), collapse = ", "),
        ". Disponibles: ", disp_txt,
        " (o los grupos \"todos\", \"vegetacion\", \"agua\", \"manglares\")."
      ),
      "Consulta la tabla completa con indices()."
    )
  }

  seleccionados <- nombres_cat[nombres_cat %in% acumulados]
  pedidos_nombre <- nombres_cat[nombres_cat %in% pedidos_nombre]

  if (!is.character(nir) || length(nir) != 1L || is.na(nir)) {
    detener(
      "El argumento 'nir' debe ser \"B08\" o \"B8A\".",
      "Usa nir = \"B08\" (10 m en Sentinel-2) o nir = \"B8A\" (todo a 20 m en Sentinel-2)."
    )
  }
  nir_norm <- toupper(trimws(nir))
  if (!(nir_norm %in% c("B08", "B8A"))) {
    detener(
      paste0("El valor \"", nir, "\" en 'nir' no es v\u00e1lido."),
      "Usa nir = \"B08\" o nir = \"B8A\"."
    )
  }

  validar_logico_unico <- function(val, nombre_arg) {
    if (!is.logical(val) || length(val) != 1L || is.na(val)) {
      detener(
        paste0("El argumento '", nombre_arg, "' debe ser TRUE o FALSE."),
        paste0("Indica TRUE o FALSE en '", nombre_arg, "'.")
      )
    }
  }

  validar_logico_unico(excluir_aerosol, "excluir_aerosol")
  validar_logico_unico(excluir_sin_clasificar, "excluir_sin_clasificar")
  validar_logico_unico(conservar_sombras, "conservar_sombras")

  list(
    seleccionados          = seleccionados,
    pedidos_nombre         = pedidos_nombre,
    nir                    = nir_norm,
    excluir_aerosol        = excluir_aerosol,
    excluir_sin_clasificar = excluir_sin_clasificar,
    conservar_sombras      = conservar_sombras
  )
}

#' Informar una sola vez qué parte de lo pedido no aplica a los sensores
#'
#' @param args Lista de `validar_argumentos_calculo()`.
#' @param cat_lista Catálogo de índices.
#' @param grupos Grupo de sensores de cada escena.
#' @return Lista con `indices_landsat` (los pedidos que existen en Landsat) y
#'   `s2_por_nombre` (los exclusivos de Sentinel-2 pedidos por su nombre).
#' @noRd
informar_alcance_indices <- function(args, cat_lista, grupos) {
  hay_s2 <- any(grupos == "S2")
  hay_landsat <- any(grupos %in% c("TM", "ETM", "OLI"))

  if (!hay_s2) {
    cambiados_s2 <- c(
      if (!identical(args$nir, "B08")) paste0("nir = \"", args$nir, "\""),
      if (isTRUE(args$excluir_sin_clasificar)) "excluir_sin_clasificar = TRUE",
      if (isTRUE(args$conservar_sombras)) "conservar_sombras = TRUE"
    )
    if (length(cambiados_s2) > 0L) {
      verbo_s2 <- if (length(cambiados_s2) == 1L) {
        " solo aplica a Sentinel-2 y no tiene efecto."
      } else {
        " solo aplican a Sentinel-2 y no tienen efecto."
      }
      informar(
        "Ninguna escena es Sentinel-2; ",
        paste(cambiados_s2, collapse = ", "),
        verbo_s2
      )
    }
  }

  solo_s2 <- names(cat_lista)[vapply(cat_lista, function(it) is.null(it$bandas_landsat), logical(1))]
  s2_en_sel <- intersect(solo_s2, args$seleccionados)
  s2_por_nombre <- intersect(s2_en_sel, args$pedidos_nombre)
  s2_por_grupo <- setdiff(s2_en_sel, s2_por_nombre)
  indices_para_landsat <- setdiff(args$seleccionados, solo_s2)

  if (hay_landsat) {
    if (length(s2_por_grupo) == 1L) {
      informar(
        "En escenas Landsat se omite ",
        s2_por_grupo,
        " porque solo existe para Sentinel-2."
      )
    } else if (length(s2_por_grupo) > 1L) {
      informar(
        "En escenas Landsat se omiten ",
        paste(s2_por_grupo, collapse = " y "),
        " porque solo existen para Sentinel-2."
      )
    }
    if (length(s2_por_nombre) > 0L && length(indices_para_landsat) > 0L) {
      if (length(s2_por_nombre) == 1L) {
        avisar(
          s2_por_nombre,
          " solo est\u00e1 disponible para Sentinel-2; se omite en Landsat y se calcula lo dem\u00e1s."
        )
      } else {
        avisar(
          paste(s2_por_nombre, collapse = " y "),
          " solo est\u00e1n disponibles para Sentinel-2; se omiten en Landsat y se calcula lo dem\u00e1s."
        )
      }
    }
  }

  list(indices_landsat = indices_para_landsat, s2_por_nombre = s2_por_nombre)
}

#' Motor interno de `calcular_indices()` con tamaño de bloque configurable para pruebas
#'
#' @param max_filas_bloque Entero positivo con el máximo de filas por bloque
#'   (64 en uso normal; configurable en pruebas unitarias).
#' @noRd
ejecutar_calcular_indices <- function(escenas, indices = "todos", nir = "B08",
                                      excluir_aerosol = FALSE,
                                      excluir_sin_clasificar = FALSE,
                                      conservar_sombras = FALSE,
                                      carpeta_temporal = NULL,
                                      max_filas_bloque = 64L) {
  max_filas_bloque <- as.integer(max_filas_bloque)
  if (length(max_filas_bloque) != 1L || is.na(max_filas_bloque) || max_filas_bloque < 1L) {
    max_filas_bloque <- 64L
  }

  cat_lista <- catalogo_indices()
  lista_esc <- validar_escenas_calculo(escenas)
  args <- validar_argumentos_calculo(
    indices                = indices,
    nir                    = nir,
    excluir_aerosol        = excluir_aerosol,
    excluir_sin_clasificar = excluir_sin_clasificar,
    conservar_sombras      = conservar_sombras,
    cat                    = cat_lista
  )
  cfg_tmp <- preparar_carpeta_temporal_calculo(carpeta_temporal)
  args$carpeta_temporal <- cfg_tmp$dir_propia

  # Seguimiento global para limpiar temporales ya terminados si el usuario
  # interrumpe con Esc en medio de un lote o si fallan todas las escenas
  lote_io <- new.env(parent = emptyenv())
  lote_io$archivos <- character(0)
  lote_io$salidas <- list()
  lote_io$exito_total <- FALSE

  on.exit({
    if (!isTRUE(lote_io$exito_total)) {
      lote_io$salidas <- list()
      archivos_pend <- unique(lote_io$archivos[nzchar(lote_io$archivos)])
      if (length(archivos_pend) > 0L || isTRUE(cfg_tmp$es_propia)) {
        gc(verbose = FALSE)
      }
      if (length(archivos_pend) > 0L) {
        unlink(archivos_pend, force = TRUE)
      }
      if (isTRUE(cfg_tmp$es_propia) && !is.null(cfg_tmp$dir_propia)) {
        if (!is.null(cfg_tmp$token)) {
          cfg_tmp$token$dir <- ""
        }
        if (exists(cfg_tmp$dir_propia, envir = .registro_carpetas_temporales, inherits = FALSE)) {
          rm(list = cfg_tmp$dir_propia, envir = .registro_carpetas_temporales)
        }
        if (dir.exists(cfg_tmp$dir_propia)) {
          unlink(cfg_tmp$dir_propia, recursive = TRUE, force = TRUE)
        }
      }
    }
  }, add = TRUE)

  grupos <- vapply(lista_esc, function(e) as.character(e$meta$grupo[1L]), character(1))
  alcance <- informar_alcance_indices(args, cat_lista, grupos)
  s2_por_nombre <- alcance$s2_por_nombre
  indices_para_landsat <- alcance$indices_landsat

  n_total <- length(lista_esc)
  es_lote <- n_total > 1L
  nombres_ok <- character(0)

  for (i in seq_len(n_total)) {
    esc <- lista_esc[[i]]
    id_esc <- names(lista_esc)[i]
    pct <- as.integer(round(100 * i / n_total))
    informar("Calculando ", i, " de ", n_total, " (", pct, " %): ", id_esc)

    grupo_i <- as.character(esc$meta$grupo[1L])
    idx_escena <- if (identical(grupo_i, "S2")) {
      args$seleccionados
    } else {
      indices_para_landsat
    }

    ejecutar_una <- function() {
      if (length(idx_escena) == 0L) {
        detalle_s2 <- if (length(s2_por_nombre) == 1L) {
          paste0(s2_por_nombre, " solo est\u00e1 disponible para Sentinel-2")
        } else {
          paste0(paste(s2_por_nombre, collapse = " y "), " solo est\u00e1n disponibles para Sentinel-2")
        }
        detener(
          paste0(
            "En la escena ", id_esc, " (", esc$meta$mision,
            ") no queda ning\u00fan \u00edndice compatible por calcular (",
            detalle_s2, ")."
          ),
          "Indica al menos un \u00edndice disponible para Landsat; consulta indices()."
        )
      }
      if (identical(grupo_i, "S2") && is.null(esc$poligono)) {
        informar(
          "La escena Sentinel-2 ", id_esc,
          " no tiene pol\u00edgono de recorte: el c\u00e1lculo tardar\u00e1 m\u00e1s y ocupar\u00e1 m\u00e1s espacio temporal. ",
          "Conviene usar un pol\u00edgono."
        )
      }
      calcular_una_escena(
        esc              = esc,
        indices_esc      = idx_escena,
        args             = args,
        cat              = cat_lista,
        max_filas_bloque = max_filas_bloque,
        dir_temporal     = cfg_tmp$dir_trabajo,
        lote_io          = lote_io
      )
    }

    res_i <- if (es_lote) {
      tryCatch(
        ejecutar_una(),
        error = function(e) {
          avisar(
            "No se pudieron calcular los \u00edndices de la escena ", id_esc,
            ": ", conditionMessage(e)
          )
          NULL
        }
      )
    } else {
      ejecutar_una()
    }

    if (!is.null(res_i)) {
      lote_io$salidas[[length(lote_io$salidas) + 1L]] <- res_i
      nombres_ok <- c(nombres_ok, id_esc)
    }
  }

  if (!length(lote_io$salidas)) {
    detener(
      "Fallaron todas las escenas solicitadas y no se pudo calcular ning\u00fan \u00edndice.",
      "Revisa los avisos anteriores para corregir las escenas o los argumentos."
    )
  }

  if (isTRUE(cfg_tmp$es_propia) && !is.null(cfg_tmp$dir_propia)) {
    informar(
      "Archivos temporales en: ", cfg_tmp$dir_propia,
      " (se borran al cerrar R con q(); si cierras la ventana directamente, pueden quedarse)."
    )
  }

  res_final <- lote_io$salidas
  names(res_final) <- nombres_ok
  lote_io$exito_total <- TRUE
  structure(res_final, class = "indices_calculados")
}

#' Verificar que el archivo o carpeta de origen de una escena siga existiendo
#'
#' Usa `meta$ruta` (nunca rutas virtuales `/vsitar/` o `/vsizip/`).
#'
#' @param esc Objeto `"escena"`.
#' @return `TRUE` invisible si existe; detiene en español si se movió o borró.
#' @noRd
verificar_origen_escena <- function(esc) {
  ruta <- esc$meta$ruta
  formato <- esc$meta$formato
  id_esc <- esc$meta$escena

  existe <- if (identical(formato, "carpeta")) {
    !is.null(ruta) && !is.na(ruta) && nzchar(ruta) && dir.exists(ruta)
  } else {
    !is.null(ruta) && !is.na(ruta) && nzchar(ruta) && file.exists(ruta)
  }

  if (!existe) {
    detener(
      paste0(
        "El archivo o carpeta de origen de la escena ", id_esc,
        " se movi\u00f3 o se borr\u00f3 desde que se abri\u00f3: ", ruta, "."
      ),
      "Vuelve a abrir la escena con leer_escenas()."
    )
  }

  invisible(TRUE)
}

#' Construir la máscara entera de bits de `QA_RADSAT` desde `meta$bandas$codigo`
#'
#' @param bandas_req Vector de nombres espectrales requeridos por el índice.
#' @param meta_bandas `data.frame` `esc$meta$bandas`.
#' @param grupo `"OLI"`, `"TM"` o `"ETM"`.
#' @return Entero con la suma de potencias de 2 a revisar en `QA_RADSAT`.
#' @noRd
mascara_radsat_desde_meta <- function(bandas_req, meta_bandas, grupo) {
  if (!is.data.frame(meta_bandas) || !all(c("resolucion", "nombre", "codigo") %in% names(meta_bandas))) {
    detener(
      "Los metadatos de bandas de la escena Landsat est\u00e1n incompletos.",
      "Vuelve a abrir la escena con leer_escenas()."
    )
  }

  sub_b <- meta_bandas[meta_bandas$resolucion == 30L, , drop = FALSE]
  pos <- match(bandas_req, sub_b$nombre)
  if (anyNA(pos)) {
    detener(
      "Faltan bandas requeridas en meta$bandas de la escena Landsat.",
      "Vuelve a abrir la escena con leer_escenas()."
    )
  }

  codigos <- as.character(sub_b$codigo[pos])
  nums <- suppressWarnings(as.integer(sub("^[^0-9]*", "", codigos)))
  if (anyNA(nums) || any(nums < 1L | nums > 15L)) {
    detener(
      "No se pudo obtener el n\u00famero de banda en meta$bandas$codigo para QA_RADSAT.",
      "Vuelve a abrir la escena con leer_escenas()."
    )
  }

  bit_extra <- if (identical(grupo, "OLI")) 11L else 9L
  bits <- unique(c(nums - 1L, bit_extra))
  as.integer(sum(2L^bits))
}

#' Evaluar la fórmula de un índice y sus códigos finales en píxeles candidatos
#'
#' Se ejecuta únicamente sobre los píxeles que ya están dentro del polígono,
#' pasaron los filtros de calidad (11 a 15), tienen dato en todas las bandas del
#' índice y ninguna banda supera `1`. Aplica la tolerancia autorizada de `1e-9`
#' al comparar el denominador mínimo (`den >= 0.005 - 1e-9`), sin aplicar
#' tolerancia en `> 1`, `< 0`, `> 0.3` ni en el rango `[-1, 1]` de `EVI`.
#'
#' @param nombre Sigla del índice.
#' @param b_p Lista con los vectores numéricos de las bandas del índice en los
#'   píxeles candidatos (en el orden requerido por la fórmula).
#' @param longitudes Vector nombrado `c(rojo, nir, swir1)` de `meta$longitudes`.
#' @param denominador_minimo Umbral mínimo del denominador (`0.005`).
#' @param l_savi Factor `L` de `SAVI` (`0.5`).
#' @return Lista con `valor` (`numeric`) y `estado` (`integer` con códigos `22`,
#'   `23`, `2`, `3` o `1`).
#' @noRd
evaluar_formula_candidatos <- function(nombre, b_p, longitudes,
                                       denominador_minimo = 0.005,
                                       l_savi = 0.5) {
  n <- length(b_p[[1L]])
  if (n == 0L) {
    return(list(valor = numeric(0), estado = integer(0)))
  }

  umbral_den <- denominador_minimo - 1e-9
  val <- rep(NA_real_, n)
  est <- integer(n)
  fuera_evi <- rep(FALSE, n)

  if (identical(nombre, "FAI")) {
    k <- (longitudes[["nir"]] - longitudes[["rojo"]]) /
      (longitudes[["swir1"]] - longitudes[["rojo"]])
    val <- b_p[[2L]] - (b_p[[1L]] + (b_p[[3L]] - b_p[[1L]]) * k)
    den_ok <- is.finite(val)
    val[!den_ok] <- NA_real_
  } else if (identical(nombre, "EVI")) {
    den <- b_p[[1L]] + 6 * b_p[[2L]] - 7.5 * b_p[[3L]] + 1
    den_ok <- !is.na(den) & (abs(den) >= umbral_den)
    if (any(den_ok)) {
      v_ok <- 2.5 * (b_p[[1L]][den_ok] - b_p[[2L]][den_ok]) / den[den_ok]
      fuera_ok <- !is.finite(v_ok) | (v_ok < -1) | (v_ok > 1)
      idx_den <- which(den_ok)
      if (any(fuera_ok)) {
        fuera_evi[idx_den[fuera_ok]] <- TRUE
      }
      if (any(!fuera_ok)) {
        val[idx_den[!fuera_ok]] <- v_ok[!fuera_ok]
      }
    }
  } else if (identical(nombre, "SAVI")) {
    ambas_neg <- (b_p[[1L]] < 0) & (b_p[[2L]] < 0)
    b1 <- pmax(b_p[[1L]], 0)
    b2 <- pmax(b_p[[2L]], 0)
    den <- b1 + b2 + l_savi
    den_ok <- (den >= umbral_den) & !ambas_neg
    if (any(den_ok)) {
      val[den_ok] <- (1 + l_savi) * (b1[den_ok] - b2[den_ok]) / den[den_ok]
    }
  } else if (identical(nombre, "MMRI")) {
    b_verde <- pmax(b_p[[1L]], 0)
    b_swir1 <- pmax(b_p[[2L]], 0)
    b_nir   <- pmax(b_p[[3L]], 0)
    b_rojo  <- pmax(b_p[[4L]], 0)
    den_mndwi <- b_verde + b_swir1
    den_ndvi  <- b_nir + b_rojo
    ok12 <- (den_mndwi >= umbral_den) & (den_ndvi >= umbral_den)
    den_ok <- rep(FALSE, n)
    if (any(ok12)) {
      abs_mndwi <- abs((b_verde[ok12] - b_swir1[ok12]) / den_mndwi[ok12])
      abs_ndvi  <- abs((b_nir[ok12] - b_rojo[ok12]) / den_ndvi[ok12])
      den_mmri  <- abs_mndwi + abs_ndvi
      ok3 <- den_mmri >= umbral_den
      if (any(ok3)) {
        idx_ok3 <- which(ok12)[ok3]
        den_ok[idx_ok3] <- TRUE
        val[idx_ok3] <- (abs_mndwi[ok3] - abs_ndvi[ok3]) / den_mmri[ok3]
      }
    }
  } else if (identical(nombre, "MVI")) {
    b_nir   <- pmax(b_p[[1L]], 0)
    b_verde <- pmax(b_p[[2L]], 0)
    b_swir1 <- pmax(b_p[[3L]], 0)
    den <- abs(b_swir1 - b_verde)
    den_ok <- den >= umbral_den
    if (any(den_ok)) {
      val[den_ok] <- abs(b_nir[den_ok] - b_verde[den_ok]) / den[den_ok]
    }
  } else {
    b1 <- pmax(b_p[[1L]], 0)
    b2 <- pmax(b_p[[2L]], 0)
    den <- b1 + b2
    den_ok <- den >= umbral_den
    if (any(den_ok)) {
      val[den_ok] <- (b1[den_ok] - b2[den_ok]) / den[den_ok]
    }
  }

  est[!den_ok] <- 22L
  if (any(fuera_evi)) {
    est[fuera_evi] <- 23L
  }

  validos <- den_ok & !fuera_evi
  if (any(validos)) {
    alguna_neg <- Reduce(`|`, lapply(b_p, function(v) v < 0))
    cod_neg <- if (nombre %in% c("FAI", "EVI")) 3L else 2L
    con_neg <- validos & alguna_neg
    sin_neg <- validos & !alguna_neg
    if (any(con_neg)) {
      est[con_neg] <- cod_neg
    }
    if (any(sin_neg)) {
      est[sin_neg] <- 1L
    }
  }

  list(valor = val, estado = est)
}

#' Leer un bloque de una capa de 20 m llevada a la malla de 10 m por coordenadas
#'
#' Usa `terra::rowFromY()` y `terra::colFromX()` sobre los centros de los
#' píxeles de 10 m, sin dividir índices entre 2, para funcionar incluso cuando
#' el recorte de 10 m empieza a la mitad de un píxel de 20 m.
#'
#' @noRd
leer_bloque_20_en_10 <- function(r20, r10, f0, nf, c20_ini, c20_nc, c20_idx) {
  filas_10 <- seq.int(f0, length.out = nf)
  filas_20 <- terra::rowFromY(r20, terra::yFromRow(r10, filas_10))
  f20_ini <- filas_20[1L]
  f20_nf <- filas_20[nf] - f20_ini + 1L
  f20_idx <- filas_20 - f20_ini + 1L

  vals_20 <- terra::readValues(
    r20,
    row   = f20_ini,
    nrows = f20_nf,
    col   = c20_ini,
    ncols = c20_nc,
    mat   = FALSE
  )
  m_20 <- matrix(vals_20, nrow = f20_nf, ncol = c20_nc, byrow = TRUE)
  as.vector(t(m_20[f20_idx, c20_idx, drop = FALSE]))
}

#' Calcular todos los índices solicitados para una sola escena
#'
#' @noRd
calcular_una_escena <- function(esc, indices_esc, args, cat, max_filas_bloque,
                                dir_temporal, lote_io) {
  estado_io <- new.env(parent = emptyenv())
  estado_io$escrituras <- list()
  estado_io$lecturas <- list()
  estado_io$mascaras_obj <- list()
  estado_io$salidas_obj <- list()
  estado_io$archivos_masc <- character(0)
  estado_io$archivos_res <- character(0)
  estado_io$exito <- FALSE

  # En Windows, terra mantiene bloqueados los archivos abiertos: siempre cerrar
  # primero escritura y lectura y soltar referencias antes de unlink(), incluso
  # ante error o interrupcion del usuario con Esc.
  on.exit({
    for (r_w in estado_io$escrituras) {
      try(terra::writeStop(r_w), silent = TRUE)
    }
    estado_io$escrituras <- list()
    for (r_r in estado_io$lecturas) {
      try(terra::readStop(r_r), silent = TRUE)
    }
    estado_io$lecturas <- list()
    estado_io$mascaras_obj <- list()
    if (!isTRUE(estado_io$exito)) {
      estado_io$salidas_obj <- list()
    }
    a_borrar <- unique(c(
      estado_io$archivos_masc,
      if (!isTRUE(estado_io$exito)) estado_io$archivos_res
    ))
    a_borrar <- a_borrar[nzchar(a_borrar)]
    if (length(a_borrar) > 0L) {
      gc(verbose = FALSE)
      unlink(a_borrar, force = TRUE)
    }
  }, add = TRUE)

  verificar_origen_escena(esc)

  id_esc <- as.character(esc$meta$escena[1L])
  grupo <- as.character(esc$meta$grupo[1L])
  es_landsat <- grupo %in% c("TM", "ETM", "OLI")
  if (!es_landsat && !identical(grupo, "S2")) {
    detener(
      paste0("El grupo de sensor \"", grupo, "\" en ", id_esc, " no es compatible."),
      "Abre escenas Landsat (TM, ETM+, OLI) o Sentinel-2 (S2) con leer_escenas()."
    )
  }

  armo_esc <- if (is.null(args$armonizacion)) {
    NULL
  } else {
    preparar_armonizacion_escena(
      cfg_armo    = args$armonizacion,
      grupo       = grupo,
      indices_esc = indices_esc,
      cat         = cat
    )
  }

  if (isTRUE(args$excluir_aerosol) && is.null(esc$aerosol)) {
    avisar(
      "En la escena ", id_esc,
      " se pidi\u00f3 excluir_aerosol = TRUE, pero la escena no trae capa de aerosol; ",
      "no se pudo aplicar la exclusi\u00f3n por aerosol."
    )
  }

  usa_aerosol <- isTRUE(args$excluir_aerosol) && !is.null(esc$aerosol)
  denominador_minimo <- 0.005
  l_savi <- 0.5

  resolucion_usada <- stats::setNames(integer(length(indices_esc)), indices_esc)
  bandas_req_idx <- vector("list", length(indices_esc))
  names(bandas_req_idx) <- indices_esc
  bandas_cod_idx <- vector("list", length(indices_esc))
  names(bandas_cod_idx) <- indices_esc
  mascaras_radsat <- stats::setNames(integer(length(indices_esc)), indices_esc)

  if (es_landsat) {
    sub_mb <- esc$meta$bandas[esc$meta$bandas$resolucion == 30L, , drop = FALSE]
    for (nm in indices_esc) {
      b_req <- cat[[nm]]$bandas_landsat
      resolucion_usada[[nm]] <- 30L
      bandas_req_idx[[nm]] <- b_req
      mascaras_radsat[[nm]] <- mascara_radsat_desde_meta(b_req, esc$meta$bandas, grupo)
      pos_b <- match(b_req, sub_mb$nombre)
      bandas_cod_idx[[nm]] <- stats::setNames(as.character(sub_mb$codigo[pos_b]), b_req)
    }
    grupos_res <- list(r30 = list(res_m = 30L, indices = indices_esc))
  } else {
    for (nm in indices_esc) {
      res_i <- cat[[nm]]$res_s2
      b_req <- cat[[nm]]$bandas_s2
      if (identical(args$nir, "B8A") && res_i == 10L) {
        res_i <- 20L
        b_req[b_req == "nir"] <- "nir_estrecho"
      }
      resolucion_usada[[nm]] <- as.integer(res_i)
      bandas_req_idx[[nm]] <- b_req
      sub_mb <- esc$meta$bandas[esc$meta$bandas$resolucion == res_i, , drop = FALSE]
      pos_b <- match(b_req, sub_mb$nombre)
      if (anyNA(pos_b)) {
        detener(
          paste0("Faltan bandas de ", res_i, " m en meta$bandas de la escena ", id_esc, "."),
          "Vuelve a abrir la escena con leer_escenas()."
        )
      }
      bandas_cod_idx[[nm]] <- stats::setNames(as.character(sub_mb$codigo[pos_b]), b_req)
    }
    grupos_res <- list()
    idx_10 <- indices_esc[resolucion_usada == 10L]
    idx_20 <- indices_esc[resolucion_usada == 20L]
    if (length(idx_10) > 0L) {
      grupos_res$r10 <- list(res_m = 10L, indices = idx_10)
    }
    if (length(idx_20) > 0L) {
      grupos_res$r20 <- list(res_m = 20L, indices = idx_20)
    }
  }

  gdal_opts <- c(
    "COMPRESS=DEFLATE",
    "ZLEVEL=1",
    "TILED=YES",
    # Cada mapa se lee después por separado: así no se descomprimen los demás
    "INTERLEAVE=BAND",
    "BIGTIFF=IF_SAFER"
  )
  codigos_todos <- codigos_estado_orden()
  bits_map <- bits_negativa_bandas()

  out_indices <- list()
  out_estado <- list()
  out_negativa <- list()
  tablas_conteo <- list()

  abrir_lectura_segura <- function(r_in, etiqueta) {
    tryCatch({
      terra::readStart(r_in)
      estado_io$lecturas[[length(estado_io$lecturas) + 1L]] <- r_in
      invisible(TRUE)
    }, error = function(e) {
      verificar_origen_escena(esc)
      if (identical(esc$meta$formato, "carpeta") && is.data.frame(esc$meta$bandas)) {
        faltan_f <- !file.exists(esc$meta$bandas$ruta)
        if (any(faltan_f)) {
          detener(
            paste0(
              "Un archivo de origen de la escena ", id_esc,
              " se movi\u00f3 o se borr\u00f3 desde que se abri\u00f3: ",
              esc$meta$bandas$ruta[which(faltan_f)[1L]], "."
            ),
            "Vuelve a abrir la escena con leer_escenas()."
          )
        }
      }
      detener(
        paste0(
          "No se pudo leer ", etiqueta, " en la escena ", id_esc,
          " (es posible que un archivo de origen se haya movido, borrado o da\u00f1ado)."
        ),
        "Verifica los archivos originales y vuelve a abrir la escena con leer_escenas()."
      )
    })
  }

  iniciar_escritura_segura <- function(r_out, ruta_tmp, wopt_cfg) {
    tryCatch({
      terra::writeStart(r_out, filename = ruta_tmp, overwrite = TRUE, wopt = wopt_cfg)
      estado_io$escrituras[[length(estado_io$escrituras) + 1L]] <- r_out
      invisible(TRUE)
    }, error = function(e) {
      detener(
        paste0("No se pudo crear el archivo temporal de salida para la escena ", id_esc, "."),
        "Revisa el espacio libre del disco y los permisos de la carpeta temporal."
      )
    })
  }

  escribir_bloque_seguro <- function(r_out, valores, f0, nf) {
    tryCatch(
      terra::writeValues(r_out, valores, start = f0, nrows = nf),
      error = function(e) {
        detener(
          paste0("Fall\u00f3 la escritura en disco al calcular la escena ", id_esc, "."),
          "Revisa el espacio libre del disco."
        )
      }
    )
  }

  cerrar_escritura_segura <- function(r_out) {
    tryCatch(
      terra::writeStop(r_out),
      error = function(e) {
        detener(
          paste0("No se pudo cerrar y guardar el archivo temporal de la escena ", id_esc, "."),
          "Revisa el espacio libre del disco."
        )
      }
    )
  }

  for (rk in names(grupos_res)) {
    g_info <- grupos_res[[rk]]
    res_m <- g_info$res_m
    idx_res <- g_info$indices
    n_idx <- length(idx_res)

    r_origen <- esc$refl[[rk]]
    if (is.null(r_origen)) {
      detener(
        paste0("La escena ", id_esc, " no contiene reflectancia en ", rk, "."),
        "Vuelve a abrir la escena con leer_escenas()."
      )
    }

    bandas_nec <- unique(unlist(bandas_req_idx[idx_res], use.names = FALSE))
    r_bandas <- r_origen[[bandas_nec]]

    masc_r <- NULL
    f_masc <- ""
    if (!is.null(esc$poligono)) {
      pl_m <- terra::rast(r_origen)
      terra::nlyr(pl_m) <- 1L
      f_masc <- gsub(
        "\\\\",
        "/",
        tempfile(
          pattern = paste0("resp_masc_", res_m, "m_"),
          tmpdir  = dir_temporal,
          fileext = ".tif"
        )
      )
      estado_io$archivos_masc <- c(estado_io$archivos_masc, f_masc)
      masc_r <- tryCatch(
        terra::rasterize(
          esc$poligono,
          pl_m,
          field      = 1L,
          background = 0L,
          touches    = FALSE,
          filename   = f_masc,
          overwrite  = TRUE,
          wopt       = list(datatype = "INT1U", progress = 0)
        ),
        error = function(e) {
          detener(
            paste0("No se pudo escribir la m\u00e1scara temporal del pol\u00edgono en ", id_esc, "."),
            "Revisa el espacio libre del disco."
          )
        }
      )
      estado_io$mascaras_obj[[rk]] <- masc_r
    }

    f_ind <- gsub(
      "\\\\",
      "/",
      tempfile(pattern = paste0("resp_ind_", res_m, "m_"), tmpdir = dir_temporal, fileext = ".tif")
    )
    f_est <- gsub(
      "\\\\",
      "/",
      tempfile(pattern = paste0("resp_est_", res_m, "m_"), tmpdir = dir_temporal, fileext = ".tif")
    )
    f_neg <- gsub(
      "\\\\",
      "/",
      tempfile(pattern = paste0("resp_neg_", res_m, "m_"), tmpdir = dir_temporal, fileext = ".tif")
    )
    nuevos_tmp <- c(f_ind, f_est, f_neg)
    estado_io$archivos_res <- c(estado_io$archivos_res, nuevos_tmp)
    lote_io$archivos <- c(lote_io$archivos, nuevos_tmp)

    r_ind <- terra::rast(r_origen)
    terra::nlyr(r_ind) <- n_idx
    names(r_ind) <- idx_res

    r_est <- terra::rast(r_origen)
    terra::nlyr(r_est) <- n_idx
    names(r_est) <- idx_res

    r_neg <- terra::rast(r_origen)
    terra::nlyr(r_neg) <- 1L
    names(r_neg) <- "REFL_NEGATIVA"

    iniciar_escritura_segura(
      r_ind,
      f_ind,
      list(datatype = "FLT4S", NAflag = -9999, gdal = gdal_opts, progress = 0)
    )
    iniciar_escritura_segura(
      r_est,
      f_est,
      list(datatype = "INT1U", NAflag = 255, gdal = gdal_opts, progress = 0)
    )
    iniciar_escritura_segura(
      r_neg,
      f_neg,
      list(datatype = "INT1U", NAflag = 255, gdal = gdal_opts, progress = 0)
    )

    abrir_lectura_segura(r_bandas, paste0("las bandas de ", res_m, " m"))
    abrir_lectura_segura(esc$calidad, "la capa de calidad")
    if (es_landsat) {
      abrir_lectura_segura(esc$saturacion, "la capa QA_RADSAT")
    }
    if (usa_aerosol) {
      abrir_lectura_segura(esc$aerosol, "la capa de aerosol")
    }
    if (!is.null(masc_r)) {
      abrir_lectura_segura(masc_r, "la m\u00e1scara del pol\u00edgono")
    }

    total_filas <- terra::nrow(r_origen)
    nc <- terra::ncol(r_origen)

    if (!es_landsat && res_m == 10L) {
      cols_20 <- terra::colFromX(esc$calidad, terra::xFromCol(r_origen, seq_len(nc)))
      c20_ini <- cols_20[1L]
      c20_nc  <- cols_20[nc] - c20_ini + 1L
      c20_idx <- cols_20 - c20_ini + 1L
    }

    inicios <- seq.int(1L, total_filas, by = max_filas_bloque)
    n_filas_bl <- pmin(max_filas_bloque, total_filas - inicios + 1L)
    conteo_mat <- matrix(0, nrow = length(codigos_todos), ncol = n_idx)
    ultimo_decil <- 0L

    masc_nube_landsat <- if (identical(grupo, "OLI")) 62L else 58L
    clases_nube_s2 <- if (isTRUE(args$conservar_sombras)) {
      c(3L, 8L, 9L, 10L, 11L)
    } else {
      c(2L, 3L, 8L, 9L, 10L, 11L)
    }

    for (b in seq_along(inicios)) {
      f0 <- inicios[b]
      nf <- n_filas_bl[b]
      n_celdas <- nf * nc

      dentro <- if (is.null(masc_r)) {
        rep(TRUE, n_celdas)
      } else {
        v_m <- terra::readValues(masc_r, row = f0, nrows = nf, mat = FALSE)
        !is.na(v_m) & (v_m == 1)
      }

      vals_b <- tryCatch(
        terra::readValues(r_bandas, row = f0, nrows = nf, mat = TRUE),
        error = function(e) {
          verificar_origen_escena(esc)
          detener(
            paste0(
              "Fall\u00f3 la lectura de las bandas de ", res_m, " m en la escena ", id_esc,
              " (es posible que un archivo de origen se haya movido, borrado o da\u00f1ado)."
            ),
            "Vuelve a abrir la escena con leer_escenas()."
          )
        }
      )
      refl_bl <- vector("list", length(bandas_nec))
      names(refl_bl) <- bandas_nec
      for (j in seq_along(bandas_nec)) {
        refl_bl[[j]] <- vals_b[, j]
      }

      if (es_landsat) {
        qa_int <- as.integer(terra::readValues(esc$calidad, row = f0, nrows = nf, mat = FALSE))
        radsat_int <- as.integer(terra::readValues(esc$saturacion, row = f0, nrows = nf, mat = FALSE))
        qa_sin_dato <- is.na(qa_int) | (bitwAnd(qa_int, 1L) != 0L)
        radsat_sin_dato <- is.na(radsat_int)
        cal_sin_dato_base <- qa_sin_dato | radsat_sin_dato
        es_nube <- !qa_sin_dato & (bitwAnd(qa_int, masc_nube_landsat) != 0L)

        es_aer_alto <- if (!usa_aerosol) {
          rep(FALSE, n_celdas)
        } else if (identical(grupo, "OLI")) {
          ae_int <- as.integer(terra::readValues(esc$aerosol, row = f0, nrows = nf, mat = FALSE))
          !is.na(ae_int) & (bitwAnd(ae_int, 192L) == 192L)
        } else {
          ae_num <- terra::readValues(esc$aerosol, row = f0, nrows = nf, mat = FALSE)
          !is.na(ae_num) & (ae_num > 0.3)
        }

        es_sin_clasif <- rep(FALSE, n_celdas)
        # REFL_NEGATIVA en Landsat no excluye por QA_RADSAT (como en los scripts)
        pasa_cal_neg <- dentro & !qa_sin_dato & !es_nube & !es_aer_alto
      } else {
        scl_vec <- if (res_m == 20L) {
          terra::readValues(esc$calidad, row = f0, nrows = nf, mat = FALSE)
        } else {
          leer_bloque_20_en_10(esc$calidad, r_origen, f0, nf, c20_ini, c20_nc, c20_idx)
        }
        scl_int <- as.integer(scl_vec)
        cal_sin_dato_base <- is.na(scl_int) | (scl_int == 0L)
        es_nube <- !cal_sin_dato_base & (scl_int %in% clases_nube_s2)
        es_sat_s2 <- !cal_sin_dato_base & (scl_int == 1L)

        es_aer_alto <- if (!usa_aerosol) {
          rep(FALSE, n_celdas)
        } else {
          ae_vec <- if (res_m == 20L) {
            terra::readValues(esc$aerosol, row = f0, nrows = nf, mat = FALSE)
          } else {
            leer_bloque_20_en_10(esc$aerosol, r_origen, f0, nf, c20_ini, c20_nc, c20_idx)
          }
          !is.na(ae_vec) & (ae_vec > 0.3)
        }

        es_sin_clasif <- if (isTRUE(args$excluir_sin_clasificar)) {
          !cal_sin_dato_base & (scl_int == 7L)
        } else {
          rep(FALSE, n_celdas)
        }

        pasa_cal_neg <- dentro & !cal_sin_dato_base & !es_nube &
          !es_sat_s2 & !es_aer_alto & !es_sin_clasif
      }

      # REFL_NEGATIVA con bits unificados en todos los sensores
      suma_neg <- integer(n_celdas)
      alguna_na_neg <- rep(FALSE, n_celdas)
      for (bn in bandas_nec) {
        vb <- refl_bl[[bn]]
        na_b <- is.na(vb)
        alguna_na_neg <- alguna_na_neg | na_b
        neg_b <- !na_b & (vb < 0)
        if (any(neg_b)) {
          suma_neg[neg_b] <- suma_neg[neg_b] + bits_map[[bn]]
        }
      }
      suma_neg[!(pasa_cal_neg & !alguna_na_neg)] <- NA_integer_
      escribir_bloque_seguro(r_neg, suma_neg, f0, nf)

      mat_ind <- matrix(NA_real_, nrow = n_celdas, ncol = n_idx)
      mat_est <- matrix(0L, nrow = n_celdas, ncol = n_idx)

      for (k in seq_len(n_idx)) {
        nm_k <- idx_res[k]
        b_req_k <- bandas_req_idx[[nm_k]]
        b_orig_k <- refl_bl[b_req_k]

        est_k <- integer(n_celdas)
        pend <- dentro

        # 11: Sin dato (en QA/SCL o en alguna banda del indice)
        alguna_na_k <- Reduce(`|`, lapply(b_orig_k, is.na))
        c11 <- pend & (cal_sin_dato_base | alguna_na_k)
        if (any(c11)) {
          est_k[c11] <- 11L
          pend <- pend & !c11
        }

        # 12: Nube, sombra, nieve o cirro
        c12 <- pend & es_nube
        if (any(c12)) {
          est_k[c12] <- 12L
          pend <- pend & !c12
        }

        # 13: Saturado o defectuoso
        es_sat_k <- if (es_landsat) {
          bitwAnd(radsat_int, mascaras_radsat[[nm_k]]) != 0L
        } else {
          es_sat_s2
        }
        c13 <- pend & es_sat_k
        if (any(c13)) {
          est_k[c13] <- 13L
          pend <- pend & !c13
        }

        # 14: Aerosol alto (solo con excluir_aerosol = TRUE)
        if (usa_aerosol) {
          c14 <- pend & es_aer_alto
          if (any(c14)) {
            est_k[c14] <- 14L
            pend <- pend & !c14
          }
        }

        # 15: Sin clasificar SCL 7 (solo Sentinel-2 con excluir_sin_clasificar = TRUE)
        if (!es_landsat && isTRUE(args$excluir_sin_clasificar)) {
          c15 <- pend & es_sin_clasif
          if (any(c15)) {
            est_k[c15] <- 15L
            pend <- pend & !c15
          }
        }

        # 21: Reflectancia mayor que 1 (sin tolerancia)
        if (any(pend)) {
          idx_p <- which(pend)
          mayor1_p <- Reduce(`|`, lapply(b_orig_k, function(v) v[idx_p] > 1))
          if (any(mayor1_p)) {
            idx_21 <- idx_p[mayor1_p]
            est_k[idx_21] <- 21L
            idx_p <- idx_p[!mayor1_p]
          }

          # 22, 23, 2, 3 y 1: formula y clasificacion final
          if (length(idx_p) > 0L) {
            b_cand <- lapply(b_orig_k, `[`, idx_p)
            ev <- evaluar_formula_candidatos(
              nombre             = nm_k,
              b_p                = b_cand,
              longitudes         = esc$meta$longitudes,
              denominador_minimo = denominador_minimo,
              l_savi             = l_savi
            )
            if (!is.null(armo_esc)) {
              forma_k <- armo_esc$formas[[nm_k]]
              if (!identical(forma_k, "ninguna")) {
                pos_val <- which(ev$estado %in% c(1L, 2L, 3L))
                if (length(pos_val) > 0L) {
                  if (identical(forma_k, "indice")) {
                    ev$valor[pos_val] <- ajustar_indice(
                      ev$valor[pos_val],
                      armo_esc$coef_todos$indice[[nm_k]]
                    )
                  } else if (identical(forma_k, "banda")) {
                    b_val <- lapply(b_cand, `[`, pos_val)
                    b_aj <- ajustar_bandas(
                      b_p      = b_val,
                      metodo   = armo_esc$metodo,
                      recortar = recortar_bandas_indice(nm_k)
                    )
                    ev2 <- evaluar_formula_candidatos(
                      nombre             = nm_k,
                      b_p                = b_aj,
                      longitudes         = armo_esc$long_oli,
                      denominador_minimo = denominador_minimo,
                      l_savi             = l_savi
                    )
                    ev$valor[pos_val] <- ev2$valor
                    cayo_22_23 <- ev2$estado %in% c(22L, 23L)
                    if (any(cayo_22_23)) {
                      pos_cayo <- pos_val[cayo_22_23]
                      ev$valor[pos_cayo] <- NA_real_
                      ev$estado[pos_cayo] <- ev2$estado[cayo_22_23]
                    }
                  }
                }
              }
            }
            mat_ind[idx_p, k] <- ev$valor
            est_k[idx_p] <- ev$estado
          }
        }

        mat_est[, k] <- est_k
        conteo_mat[, k] <- conteo_mat[, k] +
          tabulate(est_k + 1L, nbins = 24L)[codigos_todos + 1L]
      }

      escribir_bloque_seguro(r_ind, mat_ind, f0, nf)
      escribir_bloque_seguro(r_est, mat_est, f0, nf)

      fila_fin <- f0 + nf - 1L
      decil <- as.integer(floor(100 * fila_fin / total_filas)) %/% 10L
      if (decil > ultimo_decil) {
        ultimo_decil <- decil
        informar("\u00cdndices a ", res_m, " m: ", decil * 10L, " %")
      }
    }

    for (r_w in estado_io$escrituras) {
      cerrar_escritura_segura(r_w)
    }
    estado_io$escrituras <- list()

    for (r_r in estado_io$lecturas) {
      try(terra::readStop(r_r), silent = TRUE)
    }
    estado_io$lecturas <- list()

    if (nzchar(f_masc)) {
      masc_r <- NULL
      estado_io$mascaras_obj[[rk]] <- NULL
      gc(verbose = FALSE)
      unlink(f_masc, force = TRUE)
      estado_io$archivos_masc <- setdiff(estado_io$archivos_masc, f_masc)
    }

    estado_io$salidas_obj[[paste0("ind_", rk)]] <- r_ind
    estado_io$salidas_obj[[paste0("est_", rk)]] <- r_est
    estado_io$salidas_obj[[paste0("neg_", rk)]] <- r_neg

    out_indices[[rk]] <- r_ind
    out_estado[[rk]] <- r_est
    out_negativa[[rk]] <- r_neg

    for (k in seq_len(n_idx)) {
      tablas_conteo[[length(tablas_conteo) + 1L]] <- data.frame(
        resolucion = rep(as.integer(res_m), length(codigos_todos)),
        indice     = rep(idx_res[k], length(codigos_todos)),
        codigo     = codigos_todos,
        pixeles    = as.integer(conteo_mat[, k]),
        stringsAsFactors = FALSE
      )
    }
  }

  conteo_df <- do.call(rbind, tablas_conteo)
  rownames(conteo_df) <- as.character(seq_len(nrow(conteo_df)))

  # Avisos por poligono demasiado pequeno para una resolucion (todo codigo 0)
  # o indice sin ningun pixel valido
  for (rk in names(grupos_res)) {
    res_m <- grupos_res[[rk]]$res_m
    idx_res <- grupos_res[[rk]]$indices
    sub_prim <- conteo_df[
      conteo_df$resolucion == res_m & conteo_df$indice == idx_res[1L],
      ,
      drop = FALSE
    ]
    dentro_res <- sum(as.numeric(sub_prim$pixeles[sub_prim$codigo != 0L]))

    if (dentro_res == 0 && !is.null(esc$poligono)) {
      cierre_res <- if (length(idx_res) == 1L) {
        paste0("; el \u00edndice ", idx_res[1L], " de ", res_m, " m qued\u00f3 con c\u00f3digo 0 en todo.")
      } else {
        paste0("; los \u00edndices de ", res_m, " m quedaron con c\u00f3digo 0 en todo.")
      }
      avisar(
        "En la escena ", id_esc,
        ", el pol\u00edgono es demasiado peque\u00f1o para la resoluci\u00f3n de ",
        res_m, " m (no contiene el centro de ning\u00fan p\u00edxel de ", res_m,
        " m)", cierre_res
      )
      next
    }

    cods_excl <- c(11L, 12L, 13L, 14L, 15L, 21L, 22L, 23L, 0L)
    for (nm in idx_res) {
      sub_nm <- conteo_df[
        conteo_df$resolucion == res_m & conteo_df$indice == nm,
        ,
        drop = FALSE
      ]
      validos_nm <- sum(as.numeric(sub_nm$pixeles[sub_nm$codigo %in% c(1L, 2L, 3L)]))
      if (validos_nm == 0) {
        cnt_excl <- sub_nm$pixeles[match(cods_excl, sub_nm$codigo)]
        cod_frec <- cods_excl[which.max(cnt_excl)]
        motivo_txt <- descripcion_codigo_exclusion(cod_frec)
        avisar(
          "En la escena ", id_esc, ", el \u00edndice ", nm, " (", res_m,
          " m) qued\u00f3 sin ning\u00fan p\u00edxel v\u00e1lido; el motivo m\u00e1s frecuente fue: ",
          motivo_txt, "."
        )
      }
    }
  }

  meta_out <- esc$meta
  meta_out$calculo <- list(
    indices                = indices_esc,
    nir                    = if (identical(grupo, "S2")) args$nir else NA_character_,
    excluir_aerosol        = args$excluir_aerosol,
    excluir_sin_clasificar = args$excluir_sin_clasificar,
    conservar_sombras      = args$conservar_sombras,
    carpeta_temporal       = args$carpeta_temporal,
    denominador_minimo     = denominador_minimo,
    l_savi                 = l_savi,
    resolucion             = resolucion_usada,
    bandas                 = bandas_cod_idx
  )
  if (!is.null(armo_esc)) {
    meta_out$calculo$armonizacion <- armo_esc$meta
  }

  estado_io$exito <- TRUE

  structure(
    list(
      indices    = out_indices,
      estado     = out_estado,
      negativa   = out_negativa,
      conteo     = conteo_df,
      calidad    = esc$calidad,
      saturacion = esc$saturacion,
      aerosol    = esc$aerosol,
      poligono   = esc$poligono,
      meta       = meta_out
    ),
    class = "indices_escena"
  )
}
