#' Guardar todos los archivos de una escena calculada
#'
#' Primero escribe todo en una carpeta provisional `t_XXXX` dentro del destino y
#' al final cambia los archivos de lugar. Si algo falla antes, no queda nada a
#' medias.
#'
#' @param esc Objeto `"indices_escena"`.
#' @param destino Carpeta de la escena dentro de `RES_INDICES`.
#' @param prefijo `<AAAAMMDD>_<mision>`.
#' @param opciones Lista de `validar_argumentos_diagnostico()`.
#' @return `data.frame` con el diagnóstico y los datos del cálculo.
#' @noRd
guardar_resultados_escena <- function(esc, destino, prefijo, sobrescribir, opciones) {
  capas <- capas_por_guardar(esc, prefijo)
  mapas <- vapply(capas, `[[`, character(1), "archivo")
  # Cada .tif va antes que sus colores: si está abierto en QGIS, no se cambia nada de ese mapa
  finales <- c(
    as.vector(rbind(mapas, paste0(mapas, ".aux.xml"), sub("[.]tif$", ".qml", mapas))),
    paste0(prefijo, c("_CITA.txt", "_resumen.csv"))
  )
  validar_largo_rutas(file.path(destino, "t_XXXX", paste0(".p_", strrep("X", 14L), finales), fsep = "/"))

  ya_estan <- finales[file.exists(file.path(destino, finales))]
  if (length(ya_estan) && !sobrescribir) {
    detener(
      paste0(
        "Ya hay resultados en ", destino, " (por ejemplo, ", ya_estan[length(ya_estan)],
        ") y no se cambi\u00f3 nada."
      ),
      "Elige otra 'carpeta_salida' o usa sobrescribir = TRUE para reemplazarlos."
    )
  }

  tabla <- agregar_confianza(
    diagnosticar_escena(esc, opciones$buffer_interno),
    opciones$min_pixeles_validos, opciones$min_porcentaje_valido
  )
  citas <- citar_datos(esc)
  nombres_mapa <- mapas[match(
    paste(tabla$indice, tabla$resolucion_m),
    vapply(capas, function(k) paste(k$nombre, k$resolucion), character(1))
  )]
  tabla <- cbind(
    tabla,
    archivo = nombres_mapa,
    datos_del_calculo(esc, tabla$indice, citas, opciones),
    stringsAsFactors = FALSE
  )

  nueva <- !dir.exists(destino)
  crear_carpeta_salida(destino)
  temporal <- crear_carpeta_provisional(destino)
  terminado <- FALSE
  on.exit({
    unlink(temporal, recursive = TRUE, force = TRUE)
    if (nueva && !terminado && !length(list.files(destino, all.files = TRUE, no.. = TRUE))) {
      unlink(destino, recursive = TRUE, force = TRUE)
    }
  }, add = TRUE)

  paleta <- paletas_de_escena(esc$meta$calculo$indices)
  for (capa in capas) {
    ruta <- file.path(temporal, capa$archivo, fsep = "/")
    resumen <- escribir_capa(esc, capa, ruta)
    escribir_texto(
      switch(capa$tipo,
        indice   = lineas_qml_continuo(paleta[[capa$nombre]]),
        negativa = lineas_qml_negativa(resumen$conteo),
        aerosol  = lineas_qml_continuo(paleta_aerosol()),
        aerosol_alto = lineas_qml_aerosol_alto(resumen$conteo)
      ),
      sub("[.]tif$", ".qml", ruta)
    )
    escribir_texto(
      lineas_aux_xml(resumen$estadisticas, metadatos_capa(esc, capa, citas)),
      paste0(ruta, ".aux.xml")
    )
  }
  escribir_texto(citas$texto, file.path(temporal, paste0(prefijo, "_CITA.txt")))
  escribir_csv_excel(tabla, file.path(temporal, paste0(prefijo, "_resumen.csv")))

  # El .csv va al final: si esta, la escena quedo completa
  for (f in finales) {
    finalizar_archivo_provisional(
      file.path(temporal, f, fsep = "/"), file.path(destino, f, fsep = "/"), sobrescribir
    )
  }
  terminado <- TRUE
  informar("Resultados guardados en: ", destino)

  otros <- setdiff(
    list.files(destino, pattern = paste0("^", prefijo, "_.*[.]tif$")), mapas
  )
  if (length(otros)) {
    avisar(
      "En la carpeta quedan mapas de un c\u00e1lculo anterior que no est\u00e1n en el nuevo resumen: ",
      paste(otros, collapse = ", "), "."
    )
  }
  tabla$archivo <- file.path(destino, tabla$archivo, fsep = "/")
  tabla
}

#' Lista de mapas que se guardan de una escena
#'
#' @return Lista; cada elemento lleva `tipo`, `nombre`, `resolucion`, `clave` y
#'   `archivo`.
#' @noRd
capas_por_guardar <- function(esc, prefijo) {
  capa <- function(tipo, nombre, resolucion, clave = NULL) {
    list(
      tipo = tipo, nombre = nombre, resolucion = resolucion, clave = clave,
      archivo = paste0(prefijo, "_", nombre, "_", resolucion, "m.tif")
    )
  }
  metros <- function(r) as.integer(round(terra::res(r)[1L]))
  salida <- list()
  for (clave in names(esc$indices)) {
    r <- esc$indices[[clave]]
    salida <- c(salida, lapply(names(r), function(nm) capa("indice", nm, metros(r), clave)))
  }
  for (clave in names(esc$negativa)) {
    salida <- c(salida, list(capa("negativa", "REFL_NEGATIVA", metros(esc$negativa[[clave]]), clave)))
  }
  if (!is.null(esc$aerosol)) {
    oli <- identical(esc$meta$grupo, "OLI")
    salida <- c(salida, list(capa(
      if (oli) "aerosol_alto" else "aerosol", if (oli) "AEROSOL_ALTO" else "AEROSOL",
      metros(esc$aerosol)
    )))
  }
  salida
}

#' Crear una carpeta provisional corta que no exista
#'
#' @noRd
crear_carpeta_provisional <- function(destino) {
  for (intento in seq_len(20L)) {
    ruta <- file.path(destino, paste0("t_", generar_hex4_temporal(intento)), fsep = "/")
    if (!file.exists(ruta) && dir.create(ruta, showWarnings = FALSE)) {
      return(ruta)
    }
  }
  detener(
    paste0("No se pudo escribir en la carpeta ", destino, "."),
    "Revisa que tengas permiso para guardar ah\u00ed y espacio en el disco."
  )
}

#' Escribir un mapa y calcular sus estadísticas
#'
#' @return Lista con `estadisticas` (para QGIS, de los píxeles con dato del
#'   mapa) y `conteo` por código en las capas de clases.
#' @noRd
escribir_capa <- function(esc, capa, ruta) {
  est <- estadisticas_bloque()
  conteo <- numeric(64L)
  clases <- capa$tipo %in% c("negativa", "aerosol_alto")
  anotar <- function(v) {
    v <- v[!is.na(v)]
    est <<- unir_estadisticas(est, estadisticas_bloque(v))
    if (clases) conteo <<- conteo + tabulate(v + 1L, 64L)
  }
  mascara <- NULL
  if (capa$tipo %in% c("indice", "negativa")) {
    origen <- if (capa$tipo == "indice") {
      esc$indices[[capa$clave]][[capa$nombre]]
    } else {
      esc$negativa[[capa$clave]]
    }
    preparar <- function(vals) {
      anotar(vals[, 1L])
      vals
    }
  } else {
    origen <- c(esc$aerosol, esc$calidad)
    if (!is.null(esc$poligono)) {
      archivo_mascara <- tempfile("masc_", fileext = ".tif")
      on.exit(unlink(archivo_mascara, force = TRUE), add = TRUE)
      mascara <- escribir_mascara_poligono(esc$poligono, esc$aerosol, archivo_mascara)
    }
    preparar <- function(vals) {
      v <- vals[, 1L]
      v[!pasa_calidad(vals[, 2L], esc)] <- NA
      if (capa$tipo == "aerosol_alto") {
        v <- as.integer(bitwAnd(as.integer(v), 192L) == 192L)
      }
      anotar(v)
      matrix(v, ncol = 1L)
    }
  }
  grande <- terra::ncell(origen) >= 4e6
  tryCatch(
    escribir_geotiff_por_bloques(
      r_origen       = origen,
      ruta_final     = ruta,
      nombre_archivo = capa$archivo,
      nombres_capas  = capa$nombre,
      datatype       = if (clases) "INT1U" else "FLT4S",
      naflag         = if (clases) 255 else -9999,
      es_float       = !clases,
      mascara_pol    = mascara,
      por_bloque     = preparar,
      avance         = function(pct) {
        if (grande || pct == 100L) informar("Guardando ", capa$archivo, ": ", pct, " %")
      }
    ),
    error = function(e) {
      if (is.null(conditionCall(e))) stop(e)
      detener(
        paste0("No se pudo guardar ", capa$archivo, "."),
        "Revisa que haya espacio en el disco y que la imagen original siga en su carpeta. Si la moviste, vuelve a usar leer_escenas() y calcular_indices()."
      )
    }
  )
  s <- resumen_estadisticas(est)
  list(
    estadisticas = c(
      MINIMUM = s[["minimo"]], MAXIMUM = s[["maximo"]], MEAN = s[["media"]],
      STDDEV = s[["desviacion"]], VALID_PERCENT = 100 * s[["n"]] / terra::ncell(origen)
    ),
    conteo = conteo
  )
}

#' Formatear como texto los coeficientes de armonización de un índice
#'
#' Escribe los coeficientes con 15 cifras significativas y punto decimal en el
#' orden de `bandas_landsat` de `catalogo_indices()`. Devuelve `NA_character_`
#' si el índice no se ajustó.
#'
#' @param armo Lista `meta$calculo$armonizacion`.
#' @param indice Sigla del índice.
#' @param cat Catálogo de `catalogo_indices()`.
#' @return Cadena de texto o `NA_character_`.
#' @noRd
texto_coeficientes_armonizacion <- function(armo, indice, cat) {
  fila <- match(indice, armo$plan$indice)
  if (is.na(fila) || !isTRUE(armo$plan$armonizado[fila])) {
    return(NA_character_)
  }
  fmt15 <- function(v) {
    vapply(
      v,
      function(x) format(x, digits = 15, scientific = FALSE, trim = TRUE, decimal.mark = "."),
      character(1)
    )
  }
  forma <- armo$plan$forma[fila]
  if (identical(forma, "indice")) {
    ci <- armo$coeficientes$indice[[indice]]
    return(paste0(names(ci), "=", fmt15(ci), collapse = "; "))
  }
  bandas_nm <- cat[[indice]]$bandas_landsat
  partes <- vapply(bandas_nm, function(bn) {
    cb <- armo$coeficientes$banda[[bn]]
    paste0(bn, ": ", paste0(names(cb), "=", fmt15(cb), collapse = " "))
  }, character(1))
  paste(partes, collapse = "; ")
}

#' Datos del cálculo que acompañan a cada fila del CSV
#'
#' @noRd
datos_del_calculo <- function(esc, indices, citas, opciones) {
  calculo <- esc$meta$calculo
  tabla_bandas <- esc$meta$bandas
  bandas <- vapply(indices, function(nm) {
    b <- calculo$bandas[[nm]]
    paste0(names(b), "=", b, collapse = "; ")
  }, character(1))
  numero <- function(v) {
    vapply(v, format, character(1), digits = 10, scientific = FALSE, decimal.mark = ".")
  }
  conversion <- vapply(indices, function(nm) {
    b <- calculo$bandas[[nm]]
    fila <- match(b, tabla_bandas$codigo)
    paste0(
      b, ": ", numero(tabla_bandas$escala[fila]), "/", numero(tabla_bandas$suma[fila]),
      collapse = "; "
    )
  }, character(1))
  armo <- calculo$armonizacion
  fai_ajustado <- !is.null(armo) &&
    any(armo$plan$indice == "FAI" & armo$plan$armonizado)
  lon <- if (fai_ajustado) longitudes_landsat("OLI") else esc$meta$longitudes
  salida <- data.frame(
    bandas                  = unname(bandas),
    conversion_reflectancia = unname(conversion),
    longitudes_fai_nm       = ifelse(
      indices == "FAI", paste0(names(lon), "=", lon, collapse = "; "), NA_character_
    ),
    excluir_aerosol         = calculo$excluir_aerosol,
    excluir_sin_clasificar  = calculo$excluir_sin_clasificar,
    conservar_sombras       = calculo$conservar_sombras,
    denominador_minimo      = calculo$denominador_minimo,
    min_pixeles_validos     = opciones$min_pixeles_validos,
    min_porcentaje_valido   = opciones$min_porcentaje_valido,
    area_poligono_ha        = if (is.null(esc$poligono)) NA_real_ else esc$meta$area_poligono_ha,
    linea_base              = as.character(esc$meta$linea_base),
    version_paquete         = citas_version(),
    cita_datos              = paste(citas$datos, collapse = " "),
    atribucion              = paste(citas$atribucion, collapse = " "),
    stringsAsFactors = FALSE, row.names = NULL
  )
  if (is.null(armo)) {
    return(salida)
  }
  cat_idx <- catalogo_indices()
  coef_plan <- vapply(
    armo$plan$indice,
    function(nm) texto_coeficientes_armonizacion(armo, nm, cat_idx),
    character(1)
  )
  pos <- match(indices, armo$plan$indice)
  salida$metodo_armonizacion <- rep(as.character(armo$metodo), length(indices))
  salida$armonizado <- as.logical(armo$plan$armonizado[pos])
  salida$coeficientes_armonizacion <- unname(coef_plan[pos])
  salida$nota_armonizacion <- as.character(armo$plan$motivo[pos])
  salida
}

#' Versión instalada del paquete
#'
#' @noRd
citas_version <- function() {
  datos_paquete_cita()$version
}

#' Metadatos de un mapa para su `.aux.xml`
#'
#' @noRd
metadatos_capa <- function(esc, capa, citas) {
  m <- esc$meta
  bandas <- if (capa$tipo == "indice") {
    b <- m$calculo$bandas[[capa$nombre]]
    paste0(names(b), "=", b, collapse = "; ")
  }
  armo <- m$calculo$armonizacion
  armonizacion <- if (capa$tipo == "indice" && !is.null(armo)) {
    cat_idx <- catalogo_indices()
    pos <- match(capa$nombre, armo$plan$indice)
    nota <- armo$plan$motivo[pos]
    if (isTRUE(armo$plan$armonizado[pos])) {
      coef_txt <- texto_coeficientes_armonizacion(armo, capa$nombre, cat_idx)
      paste0(armo$metodo, ". ", nota, ". ", coef_txt)
    } else {
      paste0(armo$metodo, ". ", nota, ".")
    }
  }
  c(
    AUTOR            = "Emmanuel Jesus Gamez Nu\u00f1ez",
    PROGRAMA         = paste0(
      "Respectrales ", citas_version(), " (R ", as.character(getRversion()), "; terra ",
      as.character(utils::packageVersion("terra")), ")"
    ),
    FECHA_PROCESO    = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    ESCENA           = m$escena,
    MISION           = m$mision,
    FECHA_IMAGEN     = format(m$fecha, "%Y-%m-%d"),
    CAPA             = capa$nombre,
    FORMULA          = if (capa$tipo == "indice") catalogo_indices()[[capa$nombre]]$formula,
    BANDAS           = bandas,
    RESOLUCION_M     = as.character(capa$resolucion),
    ARMONIZACION     = armonizacion,
    CITA_DATOS       = paste(citas$datos, collapse = " "),
    ATRIBUCION       = paste(citas$atribucion, collapse = " "),
    CITA_PAQUETE     = paste(citas$paquete, collapse = " ")
  )
}

#' Escribir texto en UTF-8, igual en cualquier sistema
#'
#' @noRd
escribir_texto <- function(lineas, ruta) {
  con <- file(ruta, open = "wb")
  on.exit(close(con), add = TRUE)
  writeLines(enc2utf8(lineas), con, useBytes = TRUE)
  invisible(NULL)
}

#' Escribir un CSV en UTF-8 con la marca que Excel necesita para los acentos
#'
#' @noRd
escribir_csv_excel <- function(tabla, ruta) {
  tabla <- as.data.frame(lapply(tabla, function(v) {
    if (inherits(v, "Date")) format(v, "%Y-%m-%d") else if (is.character(v)) enc2utf8(v) else v
  }), stringsAsFactors = FALSE)
  con <- file(ruta, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con)
  comillas <- function(v) paste0("\"", gsub("\"", "\"\"", v, fixed = TRUE), "\"")
  celdas <- lapply(tabla, function(v) {
    texto <- if (is.character(v)) {
      comillas(v)
    } else if (is.numeric(v)) {
      vapply(v, function(x) format(x, digits = 15, scientific = FALSE, trim = TRUE, decimal.mark = "."), character(1))
    } else {
      as.character(v)
    }
    texto[is.na(v)] <- ""
    texto
  })
  writeLines(
    enc2utf8(c(paste(comillas(names(tabla)), collapse = ","), do.call(paste, c(unname(celdas), sep = ",")))),
    con, useBytes = TRUE
  )
  invisible(NULL)
}
