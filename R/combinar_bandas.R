#' Crear imágenes de color combinando tres bandas
#'
#' Junta tres bandas de cada escena en una imagen de color para interpretarla a
#' simple vista en QGIS. Se guarda un GeoTIFF en reflectancia con su estilo `.qml`,
#' que ya incluye el contraste ajustado y, si se pide, otra versión de 8 bits para
#' insertarla en un documento.
#'
#' Las imágenes de color sirven para interpretar a simple vista, no para medir. Las
#' nubes, el humo y el fuego no se quitan. El contraste se ajusta a cada imagen,
#' entre los percentiles 2 y 98 de los píxeles dentro del polígono; por ende, no
#' deben compararse los colores entre fechas ni calcularse índices con la versión de
#' 8 bits, para lo cual se utiliza [calcular_indices()].
#'
#' Una imagen con muchas nubes puede verse oscura, debido a que las nubes también
#' cuentan en el contraste. Por su parte, el fuego activo puede saturar la banda
#' `swir2` y perder detalle.
#'
#' La función acepta directamente la ruta de las imágenes, comprimidas o ya
#' descomprimidas, y las abre por sí sola. Cuando las escenas ya se abrieron con
#' [leer_escenas()], por ejemplo para calcular índices, también acepta ese resultado.
#' Los archivos que se obtienen son los mismos.
#'
#' Una escena Sentinel-2 completa ocupa cerca de 1 GB por cada combinación de 10 m,
#' por lo que conviene recortarla con un polígono.
#'
#' @section Combinaciones disponibles:
#'
#' Los tonos cambian según el lugar, la época y el contraste de cada imagen.
#'
#' | Nombre | Cómo se ve la superficie |
#' |:---|:---|
#' | `"color_verdadero"` | Como la vería una persona desde el aire. La vegetación se ve verde; el agua, oscura o azulada; lo construido, gris o claro. |
#' | `"infrarrojo"` | La vegetación se ve roja, más intensa cuanto más densa y vigorosa; el agua, casi negra; lo construido, celeste, gris o verdoso. |
#' | `"urbano"` | Lo construido se ve en tonos claros, grises o rosados; la vegetación, verde; el agua, casi negra. Atraviesa mejor la bruma. |
#' | `"vegetacion_ciudad"` | La vegetación se ve verde brillante; lo construido y el suelo desnudo, en tonos morados, rosados o anaranjados; el agua, azul oscuro o negra. |
#' | `"incendios"` | Lo quemado hace poco se ve rojo o café rojizo; la vegetación sana, verde; lo construido, rosado; el fuego activo, naranja o amarillo muy brillante. |
#'
#' @param escenas Una o varias rutas: el archivo comprimido de una escena (`.tar`,
#'   `.tar.gz`, `.tgz` o `.zip`), su carpeta descomprimida, su archivo `*_MTL.txt` o
#'   una carpeta con varias escenas. También acepta el resultado de [leer_escenas()]:
#'   completo (`todas`), una parte (`todas[1:3]`) o una sola escena (`todas[[1]]`).
#' @param combinacion Por defecto es `"todas"`. Acepta uno o varios nombres
#'   (`"color_verdadero"`, `"infrarrojo"`, `"urbano"`, `"vegetacion_ciudad"`,
#'   `"incendios"`) o tres bandas propias en orden rojo, verde y azul, como
#'   `c("nir", "rojo", "verde")`. Bandas disponibles: `azul`, `verde`, `rojo`,
#'   `nir`, `swir1`, `swir2` y, solo en Sentinel-2, `borde_rojo` y `nir_estrecho`.
#'   En Sentinel-2, si alguna banda solo existe a 20 m, la imagen se obtiene a 20 m
#'   y `nir` se cambia por `nir_estrecho`. Ninguna banda se remuestrea.
#' @param ocho_bits Por defecto es `FALSE`. Con `TRUE` se guarda, además, una versión
#'   de 8 bits (valores de 1 a 255; 0 es sin dato) con el contraste ya aplicado.
#' @param guardar Por defecto es `TRUE` y se guardan los archivos. Con `FALSE` se
#'   dejan en la carpeta temporal de R y se pierden al cerrarla.
#' @param carpeta_salida Carpeta donde se crea `RES_COMPOSICIONES/`. Por defecto es
#'   `NULL`, que usa la carpeta donde está cada escena.
#' @param sobrescribir Por defecto es `FALSE` y no se tocan los archivos que ya
#'   existan. Con `TRUE` se reemplazan cuando el nuevo está completo.
#' @param poligono Zona de estudio opcional, solo cuando `escenas` es una ruta. Por
#'   defecto es `NULL`, que usa la imagen completa. Acepta la ruta de un archivo
#'   `.shp`, `.kml`, `.kmz` o `.gpkg`, o el resultado de [leer_poligono()]. Si las
#'   escenas ya están abiertas, el polígono se indica en [leer_escenas()].
#'
#' @return Una lista de clase `"composiciones"`, siempre lista, con los nombres de
#'   las escenas. Cada elemento contiene:
#'   \item{reflectancia}{Lista con un `SpatRaster` de tres capas por combinación, en
#'   orden rojo, verde y azul. Los valores no se recortan.}
#'   \item{ocho_bits}{Lo mismo en 8 bits; `NULL` si no se pidió.}
#'   \item{limites}{`data.frame` con `combinacion`, `canal`, `banda`, `codigo`, `p2`,
#'   `p98` y `pixeles`, para las combinaciones calculadas en esta llamada.}
#'   \item{archivos}{`data.frame` con `combinacion`, `tipo` (`"reflectancia"`,
#'   `"ocho_bits"` o `"estilo"`), `ruta` y `nuevo`.}
#'   \item{meta}{Los metadatos de la escena.}
#'
#' @seealso [leer_escenas()] para abrir las imágenes una sola vez y usarlas en varias
#'   funciones, y [calcular_indices()] para calcular índices.
#'
#' @export
#'
#' @examples
#' # Imágenes de ejemplo que vienen con el paquete
#' carpeta <- system.file("ejemplos", package = "Respectrales")
#'
#' # Directo desde el archivo comprimido, recortado a las zonas de estudio
#' landsat <- file.path(carpeta, "LC08_L2SP_999999_20200310_20200319_02_T1.tar")
#' urbano <- combinar_bandas(landsat, "urbano", guardar = FALSE,
#'                           poligono = file.path(carpeta, "zonas.gpkg"))
#' terra::plotRGB(urbano[[1]]$reflectancia$urbano, stretch = "lin")
#'
#' # A partir de escenas ya abiertas
#' tabla <- buscar_escenas(carpeta)
#' esc <- leer_escenas(tabla[tabla$mision == "S2B", ])
#'
#' # Color verdadero e incendios, sin guardar archivos
#' col <- combinar_bandas(esc, c("color_verdadero", "incendios"), guardar = FALSE)
#' terra::plotRGB(col[[1]]$reflectancia$color_verdadero, stretch = "lin")
#' terra::plotRGB(col[[1]]$reflectancia$incendios, stretch = "lin")
#'
#' # Tres bandas propias, en orden rojo, verde y azul
#' propia <- combinar_bandas(esc, c("swir1", "nir", "rojo"), guardar = FALSE)
#' propia[[1]]$limites[, c("canal", "banda", "codigo", "p2", "p98")]
#'
#' \dontrun{
#' # Con imágenes propias: las cinco combinaciones, guardadas para QGIS
#' combinar_bandas("C:/imagenes", poligono = "C:/proyecto/area_estudio.gpkg",
#'                 carpeta_salida = "C:/resultados")
#'
#' # Una sola imagen, sin descomprimirla, con una versión de 8 bits para insertar
#' # en un documento
#' combinar_bandas("C:/imagenes/S2B_MSIL2A_20240505_T14QMH.zip", "infrarrojo",
#'                 ocho_bits = TRUE)
#' }
combinar_bandas <- function(escenas, combinacion = "todas", ocho_bits = FALSE,
                            guardar = TRUE, carpeta_salida = NULL,
                            sobrescribir = FALSE, poligono = NULL) {
  if (missing(escenas)) {
    detener_argumento_obligatorio(
      funcion   = "combinar_bandas",
      que_falta = "Falta indicar 'escenas' (la ruta de las im\u00e1genes o el resultado de leer_escenas()).",
      ejemplo   = "combinar_bandas(\"C:/imagenes\", \"color_verdadero\")"
    )
  }

  ejecutar_combinar_bandas(
    escenas        = escenas,
    combinacion    = combinacion,
    ocho_bits      = ocho_bits,
    guardar        = guardar,
    carpeta_salida = carpeta_salida,
    sobrescribir   = sobrescribir,
    poligono       = poligono,
    filas_bloque   = 256L
  )
}

#' Motor de `combinar_bandas()` con el tamaño de bloque como argumento interno
#'
#' @inheritParams combinar_bandas
#' @param filas_bloque Máximo de filas por bloque.
#' @noRd
ejecutar_combinar_bandas <- function(escenas, combinacion = "todas",
                                     ocho_bits = FALSE, guardar = TRUE,
                                     carpeta_salida = NULL,
                                     sobrescribir = FALSE,
                                     poligono = NULL,
                                     filas_bloque = 256L) {
  validar_argumentos_guardar(guardar = guardar, carpeta_salida = carpeta_salida)
  for (arg in c("ocho_bits", "sobrescribir")) {
    valor <- get(arg, inherits = FALSE)
    if (!is.logical(valor) || length(valor) != 1L || is.na(valor)) {
      detener(paste0("El argumento '", arg, "' debe ser TRUE o FALSE."))
    }
  }
  combinaciones <- resolver_combinacion(combinacion)
  if (is.character(escenas)) {
    escenas <- leer_escenas(escenas, poligono = poligono)
  } else if (!is.null(poligono)) {
    detener(
      "El argumento 'poligono' solo se usa cuando 'escenas' es la ruta de las im\u00e1genes.",
      "Si ya las abriste, indica el pol\u00edgono en leer_escenas()."
    )
  }
  lista_esc <- validar_escenas_calculo(escenas, funcion = "combinar_bandas()")

  dir_tmp <- NULL
  exito <- FALSE
  if (!guardar) {
    sin_efecto <- c(
      if (!is.null(carpeta_salida)) "'carpeta_salida'",
      if (sobrescribir) "'sobrescribir'"
    )
    if (length(sin_efecto)) {
      informar(
        "Con guardar = FALSE no ", if (length(sin_efecto) > 1L) "tienen" else "tiene",
        " efecto ", paste(sin_efecto, collapse = " ni "), "."
      )
    }
    dir_tmp <- gsub("\\\\", "/", tempfile("comp_"))
    dir.create(dir_tmp)
    on.exit({
      if (!exito) unlink(dir_tmp, recursive = TRUE, force = TRUE)
    }, add = TRUE)
  }

  if (any(vapply(lista_esc, function(e) {
    identical(as.character(e$meta$grupo[1L]), "S2") && is.null(e$poligono)
  }, logical(1)))) {
    informar(
      "Hay im\u00e1genes Sentinel-2 completas, sin pol\u00edgono: cada combinaci\u00f3n de 10 m ocupa cerca de 1 GB ",
      "y las de 20 m, cerca de una cuarta parte. Conviene usar un pol\u00edgono o pedir una sola combinaci\u00f3n."
    )
  }

  n_total <- length(lista_esc)
  es_lote <- n_total > 1L
  # Se calcula una sola vez: normalizePath() puede dar otro texto para la misma
  # carpeta cuando la primera escena ya la creó (ruta relativa o corta de Windows).
  base_salida <- if (!is.null(dir_tmp)) {
    dir_tmp
  } else if (!is.null(carpeta_salida)) {
    normalizePath(trimws(carpeta_salida), winslash = "/", mustWork = FALSE)
  }
  carpetas_usadas <- character(0)
  salidas <- list()
  aviso_nir <- FALSE

  for (i in seq_len(n_total)) {
    esc <- lista_esc[[i]]
    id_esc <- names(lista_esc)[i]
    informar(
      "Combinando ", i, " de ", n_total, " (",
      as.integer(round(100 * i / n_total)), " %): ", id_esc
    )

    if (attr(combinaciones, "propia") && !aviso_nir &&
        identical(as.character(esc$meta$grupo[1L]), "S2") &&
        "nir" %in% combinaciones[[1L]] &&
        !all(combinaciones[[1L]] %in% names(esc$refl$r10))) {
      informar(
        "En Sentinel-2 esta combinaci\u00f3n sale a 20 m, as\u00ed que 'nir' (B08) se cambia por 'nir_estrecho' (B8A)."
      )
      aviso_nir <- TRUE
    }

    ejecutar_una <- function() {
      base <- if (is.null(base_salida)) dirname(esc$meta$ruta) else base_salida
      nombres <- nombres_salida_escena(esc$meta, sufijo_de_escena(esc))
      destino <- file.path(base, "RES_COMPOSICIONES", nombres$subcarpeta, fsep = "/")
      if (destino %in% carpetas_usadas) {
        detener(
          paste0(
            "Otra de las escenas tiene la misma fecha, misi\u00f3n y zona (",
            nombres$subcarpeta, "), y sus archivos se llamar\u00edan igual."
          ),
          "Proc\u00e9sala aparte, con otra 'carpeta_salida'."
        )
      }
      carpetas_usadas <<- c(carpetas_usadas, destino)
      combinar_una_escena(
        esc           = esc,
        combinaciones = combinaciones,
        ocho_bits     = ocho_bits,
        dir_destino   = destino,
        prefijo       = nombres$prefijo,
        sobrescribir  = sobrescribir,
        informar_ruta = guardar,
        filas_bloque  = filas_bloque
      )
    }

    res_i <- if (es_lote) {
      tryCatch(ejecutar_una(), error = function(e) {
        avisar("No se pudo combinar la escena ", id_esc, ": ", conditionMessage(e))
        NULL
      })
    } else {
      ejecutar_una()
    }
    if (!is.null(res_i)) {
      salidas[[id_esc]] <- res_i
    }
  }

  if (!length(salidas)) {
    detener(
      "Fallaron todas las escenas y no se cre\u00f3 ninguna imagen de color.",
      "Revisa los avisos anteriores."
    )
  }

  exito <- TRUE
  structure(salidas, class = "composiciones")
}

#' Sufijo de la carpeta de resultados de una escena
#'
#' @param esc Objeto `"escena"`.
#' @return `""`, `"_nombre"` o `"_recorte"`.
#' @noRd
sufijo_de_escena <- function(esc) {
  sufijo <- esc$meta$sufijo
  if (is.character(sufijo) && length(sufijo) == 1L && !is.na(sufijo)) {
    sufijo
  } else if (is.null(esc$poligono)) {
    ""
  } else {
    "_recorte"
  }
}

#' Crear todas las combinaciones de una escena
#'
#' @return Objeto `"composiciones_escena"`.
#' @noRd
combinar_una_escena <- function(esc, combinaciones, ocho_bits, dir_destino,
                                prefijo, sobrescribir, informar_ruta,
                                filas_bloque) {
  verificar_origen_escena(esc)

  mascaras <- new.env(parent = emptyenv())
  archivos_masc <- character(0)
  on.exit(unlink(archivos_masc, force = TRUE), add = TRUE)
  obtener_mascara <- function(plan) {
    if (is.null(esc$poligono)) {
      return(NULL)
    }
    if (is.null(mascaras[[plan$clave]])) {
      f <- tempfile(paste0("masc_", plan$clave, "_"), fileext = ".tif")
      archivos_masc <<- c(archivos_masc, f)
      mascaras[[plan$clave]] <- escribir_mascara_poligono(
        esc$poligono, esc$refl[[plan$clave]], f
      )
    }
    mascaras[[plan$clave]]
  }

  varias <- length(combinaciones) > 1L
  partes <- list()
  for (nombre in names(combinaciones)) {
    hacer <- function() {
      tryCatch(
        crear_composicion(
          esc             = esc,
          nombre          = nombre,
          bandas          = combinaciones[[nombre]],
          obtener_mascara = obtener_mascara,
          ocho_bits       = ocho_bits,
          dir_destino     = dir_destino,
          prefijo         = prefijo,
          sobrescribir    = sobrescribir,
          filas_bloque    = filas_bloque
        ),
        error = function(e) {
          # Los errores del paquete no llevan llamada; los de terra, si
          if (is.null(conditionCall(e))) stop(e)
          verificar_origen_escena(esc)
          detener(
            paste0("No se pudo leer la escena o escribir en ", dir_destino, "."),
            "Revisa que haya espacio libre, que tengas permiso para escribir en esa carpeta y que la imagen est\u00e9 completa."
          )
        }
      )
    }
    parte <- if (varias) {
      tryCatch(hacer(), error = function(e) {
        avisar("No se pudo crear ", nombre, " de la escena ", esc$meta$escena, ": ", conditionMessage(e))
        NULL
      })
    } else {
      hacer()
    }
    if (!is.null(parte)) {
      partes[[nombre]] <- parte
    }
  }

  archivos <- do.call(rbind, lapply(unname(partes), `[[`, "archivos"))
  if (is.null(archivos) || !nrow(archivos)) {
    detener(
      paste0("No qued\u00f3 ninguna imagen de color de la escena ", esc$meta$escena, "."),
      "Revisa los avisos anteriores."
    )
  }
  if (informar_ruta) {
    if (any(archivos$nuevo)) {
      informar("Im\u00e1genes de color guardadas en: ", dir_destino)
    } else {
      informar("No hubo archivos nuevos por escribir en: ", dir_destino)
    }
  }

  limites <- do.call(rbind, lapply(unname(partes), `[[`, "limites"))
  if (is.null(limites)) {
    limites <- tabla_limites_vacia()
  }
  quitar_nulos <- function(x) x[!vapply(x, is.null, logical(1))]
  structure(
    list(
      reflectancia = quitar_nulos(lapply(partes, `[[`, "reflectancia")),
      ocho_bits    = if (ocho_bits) quitar_nulos(lapply(partes, `[[`, "ocho_bits")),
      limites      = limites,
      archivos     = archivos,
      meta         = esc$meta
    ),
    class = "composiciones_escena"
  )
}

#' Tabla de límites sin filas
#' @noRd
tabla_limites_vacia <- function() {
  data.frame(
    combinacion = character(0), canal = character(0), banda = character(0),
    codigo = character(0), p2 = numeric(0), p98 = numeric(0),
    pixeles = numeric(0), stringsAsFactors = FALSE
  )
}

#' Crear los archivos de una combinación
#'
#' @param obtener_mascara Función que devuelve la máscara del polígono para la
#'   resolución del plan, o `NULL`.
#' @return Lista con `reflectancia`, `ocho_bits`, `limites` y `archivos`.
#' @noRd
crear_composicion <- function(esc, nombre, bandas, obtener_mascara, ocho_bits,
                              dir_destino, prefijo, sobrescribir, filas_bloque) {
  plan <- bandas_de_combinacion(bandas, esc)
  r <- esc$refl[[plan$clave]][[plan$bandas]]
  nombres_capas <- nombres_capas_composicion(plan)

  rutas <- rutas_composicion(dir_destino, prefijo, nombre, plan$resolucion)
  ruta_refl <- rutas[["reflectancia"]]
  ruta_qml <- rutas[["estilo"]]
  ruta_8 <- rutas[["ocho_bits"]]
  validar_largo_rutas(c(ruta_refl, ruta_qml, if (ocho_bits) ruta_8))

  archivos <- list()
  anotar <- function(tipo, ruta, nuevo) {
    archivos[[length(archivos) + 1L]] <<- data.frame(
      combinacion = nombre, tipo = tipo, ruta = ruta, nuevo = nuevo,
      stringsAsFactors = FALSE
    )
  }

  hacer_refl <- sobrescribir || !file.exists(ruta_refl)
  hacer_8 <- ocho_bits && (sobrescribir || !file.exists(ruta_8))
  salida <- list(reflectancia = NULL, ocho_bits = NULL, limites = NULL)

  if (!hacer_refl) {
    salida$reflectancia <- abrir_composicion_existente(ruta_refl, r, nombres_capas)
    if (!is.null(salida$reflectancia)) {
      anotar("reflectancia", ruta_refl, FALSE)
      if (file.exists(ruta_qml)) anotar("estilo", ruta_qml, FALSE)
    }
  }

  if (hacer_refl || hacer_8) {
    crear_carpeta_salida(dir_destino)
    masc <- obtener_mascara(plan)
    conteo <- matrix(0, nrow = 65535L, ncol = 3L)
    limites <- NULL

    preparar <- function(vals) {
      vals[rowSums(is.na(vals)) > 0, ] <- NA_real_
      vals
    }
    contar <- function(vals) {
      vals <- preparar(vals)
      for (k in 1:3) {
        dn <- round((vals[, k] - plan$tabla$suma[k]) / plan$tabla$escala[k])
        conteo[, k] <<- conteo[, k] + tabulate(dn, 65535L)
      }
      vals
    }
    cerrar_conteo <- function() {
      n <- sum(conteo[, 1L])
      if (n == 0) {
        detener(
          paste0("La combinaci\u00f3n ", nombre, " no tiene ning\u00fan p\u00edxel con dato en sus tres bandas."),
          "Revisa que el pol\u00edgono caiga en una parte con datos de la imagen y que no sea m\u00e1s peque\u00f1o que un p\u00edxel."
        )
      }
      lim <- vapply(1:3, function(k) {
        percentil_desde_conteo(
          conteo[, k], c(0.02, 0.98), plan$tabla$escala[k], plan$tabla$suma[k]
        )
      }, numeric(2))
      limites <<- data.frame(
        combinacion = nombre, canal = c("rojo", "verde", "azul"),
        banda = plan$bandas, codigo = plan$tabla$codigo,
        p2 = lim[1L, ], p98 = lim[2L, ], pixeles = n, stringsAsFactors = FALSE
      )
    }
    # Una imagen chica se termina en un instante: basta con avisar que terminó.
    es_chica <- terra::ncell(r) < 4e6
    avance <- function(detalle) {
      function(pct) {
        if (!es_chica || pct == 100L) {
          informar(nombre, detalle, ": ", pct, " %")
        }
      }
    }

    if (hacer_refl) {
      escribir_geotiff_por_bloques(
        r_origen           = r,
        ruta_final         = ruta_refl,
        nombre_archivo     = basename(ruta_refl),
        nombres_capas      = nombres_capas,
        datatype           = "FLT4S",
        naflag             = -9999,
        es_float           = TRUE,
        mascara_pol        = masc,
        opciones_extra     = c("ZLEVEL=1", "PHOTOMETRIC=RGB"),
        por_bloque         = contar,
        antes_de_finalizar = cerrar_conteo,
        avance             = avance(paste0(" a ", plan$resolucion, " m")),
        sobrescribir       = sobrescribir,
        filas_bloque       = filas_bloque
      )
      unlink(paste0(ruta_refl, ".aux.xml"), force = TRUE)
      salida$reflectancia <- terra::rast(ruta_refl)
      anotar("reflectancia", ruta_refl, TRUE)
      hacer_qml <- sobrescribir || !file.exists(ruta_qml)
      if (hacer_qml) {
        escribir_qml_color(ruta_qml, limites$p2, limites$p98)
      } else {
        avisar(
          "El estilo ya existe y no se sobrescribi\u00f3: ", ruta_qml,
          ". Usa sobrescribir = TRUE si deseas generarlo de nuevo."
        )
      }
      anotar("estilo", ruta_qml, hacer_qml)
    } else {
      recorrer_por_bloques(
        r, masc, contar, avance(": calculando el contraste"), filas_bloque
      )
      cerrar_conteo()
    }

    planas <- limites$p98 <= limites$p2
    if (any(planas)) {
      avisar(
        "En ", nombre, " de la escena ", esc$meta$escena,
        ", estas bandas tienen casi el mismo valor en toda la zona y se ven sin contraste: ",
        paste(limites$banda[planas], collapse = ", "), "."
      )
    }

    if (hacer_8) {
      escribir_geotiff_por_bloques(
        r_origen       = r,
        ruta_final     = ruta_8,
        nombre_archivo = basename(ruta_8),
        nombres_capas  = nombres_capas,
        datatype       = "INT1U",
        naflag         = 0,
        es_float       = FALSE,
        mascara_pol    = masc,
        opciones_extra = c("ZLEVEL=1", "PHOTOMETRIC=RGB"),
        por_bloque     = function(vals) {
          estirar_ocho_bits(preparar(vals), limites$p2, limites$p98)
        },
        avance         = avance(" en 8 bits"),
        sobrescribir   = sobrescribir,
        filas_bloque   = filas_bloque
      )
      unlink(paste0(ruta_8, ".aux.xml"), force = TRUE)
      salida$ocho_bits <- terra::rast(ruta_8)
      anotar("ocho_bits", ruta_8, TRUE)
    }
    salida$limites <- limites
  }

  if (ocho_bits && !hacer_8) {
    salida$ocho_bits <- abrir_composicion_existente(ruta_8, r, nombres_capas)
    if (!is.null(salida$ocho_bits)) {
      anotar("ocho_bits", ruta_8, FALSE)
    }
  }
  if (sobrescribir && !ocho_bits && file.exists(ruta_8)) {
    avisar(
      "Se reemplaz\u00f3 ", basename(ruta_refl), ", pero qued\u00f3 la versi\u00f3n anterior de 8 bits: ", ruta_8,
      ". Usa ocho_bits = TRUE para actualizarla o b\u00f3rrala."
    )
  }

  salida$archivos <- do.call(rbind, archivos)
  salida
}

#' Rutas de los archivos de una combinación
#'
#' @return Vector nombrado: `reflectancia`, `estilo` y `ocho_bits`.
#' @noRd
rutas_composicion <- function(dir_destino, prefijo, nombre, resolucion) {
  tallo <- file.path(
    dir_destino, paste0(prefijo, "_", nombre, "_", resolucion, "m"), fsep = "/"
  )
  c(
    reflectancia = paste0(tallo, ".tif"),
    estilo       = paste0(tallo, ".qml"),
    ocho_bits    = paste0(tallo, "_8bits.tif")
  )
}

#' Nombres de las tres capas de una combinación
#'
#' @param plan Lista de `bandas_de_combinacion()`.
#' @noRd
nombres_capas_composicion <- function(plan) {
  paste0(plan$bandas, "_", sub("^SR_", "", plan$tabla$codigo))
}

#' Abrir una composición existente si es de la misma zona y de las mismas bandas
#'
#' @return `SpatRaster`, o `NULL` si no coincide. No avisa.
#' @noRd
abrir_si_coincide <- function(ruta, r_ref, nombres_capas) {
  previo <- tryCatch(suppressWarnings(terra::rast(ruta)), error = function(e) NULL)
  coincide <- !is.null(previo) && identical(names(previo), nombres_capas) &&
    misma_cuadricula(previo, r_ref)
  if (coincide) previo else NULL
}

#' ¿Dos rásters tienen la misma cuadrícula, extensión y sistema de coordenadas?
#'
#' @noRd
misma_cuadricula <- function(a, b) {
  isTRUE(tryCatch(
    suppressWarnings(terra::compareGeom(a, b, lyrs = FALSE, crs = TRUE, ext = TRUE,
      rowcol = TRUE, res = TRUE, stopOnError = FALSE)),
    error = function(e) FALSE
  ))
}

#' Abrir una composición que ya existía si corresponde a la misma zona y bandas
#'
#' @param ruta GeoTIFF existente.
#' @param r_ref `SpatRaster` con la geometría esperada.
#' @param nombres_capas Nombres de capa esperados.
#' @return `SpatRaster`, o `NULL` si no coincide. Siempre avisa.
#' @noRd
abrir_composicion_existente <- function(ruta, r_ref, nombres_capas) {
  previo <- abrir_si_coincide(ruta, r_ref, nombres_capas)
  if (!is.null(previo)) {
    avisar(
      "El archivo ya existe y no se sobrescribi\u00f3: ", ruta,
      ". Usa sobrescribir = TRUE si deseas generarlo de nuevo."
    )
    return(previo)
  }
  avisar(
    "El archivo ya existe, pero parece de otra zona o de otras bandas, as\u00ed que no se us\u00f3 ni se cambi\u00f3: ", ruta,
    ". Elige otra 'carpeta_salida' o usa sobrescribir = TRUE para reemplazarlo."
  )
  NULL
}

#' Recorrer un ráster por bloques sin escribir nada
#'
#' @noRd
recorrer_por_bloques <- function(r, mascara_pol, por_bloque, avance, filas_bloque) {
  terra::readStart(r)
  on.exit(try(terra::readStop(r), silent = TRUE), add = TRUE)
  if (!is.null(mascara_pol)) {
    terra::readStart(mascara_pol)
    on.exit(try(terra::readStop(mascara_pol), silent = TRUE), add = TRUE)
  }
  total <- terra::nrow(r)
  ultimo_decil <- 0L
  for (f0 in seq.int(1L, total, by = filas_bloque)) {
    nf <- min(filas_bloque, total - f0 + 1L)
    vals <- terra::readValues(r, row = f0, nrows = nf, mat = TRUE)
    if (!is.null(mascara_pol)) {
      dentro <- terra::readValues(mascara_pol, row = f0, nrows = nf, mat = FALSE)
      vals[is.na(dentro) | dentro != 1, ] <- NA_real_
    }
    por_bloque(vals)
    decil <- as.integer(floor(100 * (f0 + nf - 1L) / total)) %/% 10L
    if (decil > ultimo_decil) {
      ultimo_decil <- decil
      avance(decil * 10L)
    }
  }
  invisible(NULL)
}

#' Percentiles exactos a partir del conteo de valores originales (DN)
#'
#' Misma definición que `stats::quantile(type = 7)`.
#'
#' @param conteo Vector donde la posición `i` es el número de píxeles con DN `i`.
#' @param p Probabilidades de 0 a 1.
#' @param escala,suma Conversión a reflectancia: `DN * escala + suma`.
#' @return Percentiles en reflectancia.
#' @noRd
percentil_desde_conteo <- function(conteo, p, escala, suma) {
  acumulado <- cumsum(conteo)
  h <- (acumulado[length(acumulado)] - 1) * p + 1
  valor_en <- function(pos) {
    vapply(pos, function(q) which(acumulado >= q)[1L], integer(1)) * escala + suma
  }
  bajo <- valor_en(floor(h))
  bajo + (h - floor(h)) * (valor_en(ceiling(h)) - bajo)
}

#' Pasar reflectancia a 8 bits entre dos límites por banda
#'
#' @param vals Matriz de tres columnas.
#' @param p2,p98 Límites de cada columna.
#' @return Matriz con valores de 1 a 255 y `NA`; 128 en bandas sin contraste.
#' @noRd
estirar_ocho_bits <- function(vals, p2, p98) {
  for (k in seq_len(ncol(vals))) {
    v <- vals[, k]
    vals[, k] <- if (p98[k] > p2[k]) {
      1 + round(254 * pmin(1, pmax(0, (v - p2[k]) / (p98[k] - p2[k]))))
    } else {
      ifelse(is.na(v), NA_real_, 128)
    }
  }
  vals
}

#' Escribir el estilo de QGIS de una imagen de color de tres bandas
#'
#' @param ruta Ruta del `.qml`.
#' @param minimos,maximos Límites de contraste de las bandas 1, 2 y 3.
#' @return `NULL` invisible.
#' @noRd
escribir_qml_color <- function(ruta, minimos, maximos) {
  maximos <- ifelse(maximos > minimos, maximos, minimos + 0.0001)
  numero <- function(x) formatC(x, format = "f", digits = 8, decimal.mark = ".")
  contraste <- function(k, etiqueta) {
    c(
      paste0("      <", etiqueta, "ContrastEnhancement>"),
      paste0("        <minValue>", numero(minimos[k]), "</minValue>"),
      paste0("        <maxValue>", numero(maximos[k]), "</maxValue>"),
      "        <algorithm>StretchToMinimumMaximum</algorithm>",
      paste0("      </", etiqueta, "ContrastEnhancement>")
    )
  }
  lineas <- c(
    "<!DOCTYPE qgis PUBLIC 'http://mrcc.com/qgis.dtd' 'SYSTEM'>",
    "<qgis version=\"3.28.0\" styleCategories=\"Symbology\">",
    "  <pipe>",
    paste0(
      "    <rasterrenderer type=\"multibandcolor\" opacity=\"1\" alphaBand=\"-1\" ",
      "redBand=\"1\" greenBand=\"2\" blueBand=\"3\" nodataColor=\"\">"
    ),
    "      <rasterTransparency/>",
    "      <minMaxOrigin>",
    "        <limits>None</limits>",
    "        <extent>WholeRaster</extent>",
    "        <statAccuracy>Estimated</statAccuracy>",
    "        <cumulativeCutLower>0.02</cumulativeCutLower>",
    "        <cumulativeCutUpper>0.98</cumulativeCutUpper>",
    "        <stdDevFactor>2</stdDevFactor>",
    "      </minMaxOrigin>",
    contraste(1L, "red"),
    contraste(2L, "green"),
    contraste(3L, "blue"),
    "    </rasterrenderer>",
    "    <brightnesscontrast brightness=\"0\" contrast=\"0\" gamma=\"1\"/>",
    "    <huesaturation colorizeOn=\"0\" grayscaleMode=\"0\" saturation=\"0\"/>",
    "    <rasterresampler maxOversampling=\"2\"/>",
    "  </pipe>",
    "  <blendMode>0</blendMode>",
    "</qgis>"
  )
  ruta_prov <- gsub("\\\\", "/", tempfile(".p_", tmpdir = dirname(ruta), fileext = ".qml"))
  on.exit(unlink(ruta_prov, force = TRUE), add = TRUE)
  writeLines(lineas, ruta_prov, useBytes = TRUE)
  finalizar_archivo_provisional(ruta_prov, ruta, sobrescribir = TRUE)
  invisible(NULL)
}

#' Mostrar un resumen compacto de un objeto de clase `composiciones`
#'
#' Imprime una línea por escena con su número, fecha, misión y zona, y debajo una
#' por combinación con su resolución. Cierra con un ejemplo para ver una imagen.
#'
#' @param x Objeto de clase `"composiciones"` devuelto por [combinar_bandas()].
#' @param ... Argumentos adicionales (sin uso, por compatibilidad con
#'   [base::print()]).
#'
#' @return Devuelve `x` de forma invisible.
#' @export
print.composiciones <- function(x, ...) {
  n <- length(x)
  cat(n, if (n == 1L) " escena" else " escenas", " con im\u00e1genes de color:\n", sep = "")

  otra_sesion <- FALSE
  ejemplo <- NULL
  for (i in seq_len(n)) {
    esc <- x[[i]]
    m <- esc$meta
    zona_txt <- if (is.null(m$zona) || is.na(m$zona) || !nzchar(m$zona)) "sin zona" else m$zona
    cat(sprintf("  [%d] %s | %s | %s\n", i, format(m$fecha, "%Y-%m-%d"), m$mision, zona_txt))

    combs <- unique(esc$archivos$combinacion)
    for (nombre in combs) {
      de_esta <- esc$archivos[esc$archivos$combinacion == nombre, , drop = FALSE]
      res_txt <- sub(".*_([0-9]+)m(_8bits)?\\.[a-z]+$", "\\1", de_esta$ruta[1L])
      extra <- if ("ocho_bits" %in% de_esta$tipo) " + 8 bits" else ""
      cat("      ", nombre, " (", res_txt, " m)", extra, "\n", sep = "")
    }

    rasters <- c(esc$reflectancia, esc$ocho_bits)
    otra_sesion <- otra_sesion || any(vapply(rasters, puntero_terra_otra_sesion, logical(1)))
    if (is.null(ejemplo) && length(esc$reflectancia)) {
      ejemplo <- paste0("res[[", i, "]]$reflectancia$", names(esc$reflectancia)[1L])
    }
  }

  if (otra_sesion) {
    cat(
      "Nota: este resultado es de otra sesi\u00f3n de R; abre los archivos con terra::rast() o vuelve a ejecutar combinar_bandas().\n"
    )
  } else if (!is.null(ejemplo)) {
    cat(
      "Para ver una imagen: terra::plotRGB(", ejemplo, ", stretch = \"lin\")\n",
      "(cambia \"res\" por el nombre que le diste a tu resultado)\n",
      sep = ""
    )
  }
  invisible(x)
}

#' Extraer un subconjunto de resultados conservando la clase `composiciones`
#'
#' @param x Objeto de clase `"composiciones"` devuelto por [combinar_bandas()].
#' @param i Índices enteros, lógicos o nombres de las escenas a extraer.
#'
#' @return Un objeto de clase `"composiciones"` con los elementos seleccionados.
#' @export
`[.composiciones` <- function(x, i) {
  if (missing(i)) {
    return(x)
  }
  sub <- unclass(x)[i]
  if (all(vapply(sub, inherits, logical(1), what = "composiciones_escena"))) {
    structure(sub, class = "composiciones")
  } else {
    sub
  }
}
