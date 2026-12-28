#' Validar los argumentos de `procesar_escenas()` antes de abrir nada
#'
#' @param extra Lista con lo recibido en `...`.
#' @return Lista `plan` con las opciones ya interpretadas.
#' @noRd
validar_argumentos_procesar <- function(indices, combinacion, nucleos,
                                        carpeta_salida, sobrescribir, extra) {
  de_calculo <- c("nir", "excluir_aerosol", "excluir_sin_clasificar", "conservar_sombras")
  de_tabla <- c("buffer_interno", "min_pixeles_validos", "min_porcentaje_valido")
  permitidos <- c(de_calculo, de_tabla, "ocho_bits")
  nombres <- names(extra)
  if (length(extra) && (is.null(nombres) || !all(nombres %in% permitidos) || anyDuplicated(nombres))) {
    raros <- setdiff(nombres[nzchar(nombres)], permitidos)
    detener(
      if (length(raros)) {
        paste0("procesar_escenas() no conoce el argumento '", raros[1L], "'.")
      } else {
        "procesar_escenas() recibi\u00f3 una opci\u00f3n sin nombre o repetida."
      },
      paste0(
        "Las opciones adicionales son '", paste(permitidos, collapse = "', '"),
        "'. Escr\u00edbelas con su nombre, por ejemplo: buffer_interno = 1."
      )
    )
  }

  opcion <- function(nombre, valor) if (nombre %in% nombres) extra[[nombre]] else valor
  calculo <- validar_argumentos_calculo(
    indices                = indices,
    nir                    = opcion("nir", "B08"),
    excluir_aerosol        = opcion("excluir_aerosol", FALSE),
    excluir_sin_clasificar = opcion("excluir_sin_clasificar", FALSE),
    conservar_sombras      = opcion("conservar_sombras", FALSE),
    cat                    = catalogo_indices()
  )
  tabla <- do.call(validar_argumentos_diagnostico, extra[intersect(de_tabla, nombres)])

  ocho_bits <- opcion("ocho_bits", FALSE)
  if (!is.logical(ocho_bits) || length(ocho_bits) != 1L || is.na(ocho_bits)) {
    detener("El argumento 'ocho_bits' debe ser TRUE o FALSE.")
  }
  if (!is.logical(sobrescribir) || length(sobrescribir) != 1L || is.na(sobrescribir)) {
    detener("El argumento 'sobrescribir' debe ser TRUE o FALSE.")
  }
  validar_argumentos_guardar(guardar = TRUE, carpeta_salida = carpeta_salida)
  if (!is.numeric(nucleos) || length(nucleos) != 1L || !is.finite(nucleos) ||
      nucleos < 1 || nucleos != round(nucleos)) {
    detener(
      "El argumento 'nucleos' debe ser un n\u00famero entero de 1 en adelante.",
      "Usa nucleos = 1 para procesar una imagen a la vez."
    )
  }

  list(
    calculo       = calculo,
    tabla         = tabla,
    combinaciones = if (!is.null(combinacion)) resolver_combinacion(combinacion),
    ocho_bits     = ocho_bits,
    sobrescribir  = sobrescribir,
    nucleos       = as.integer(min(nucleos, 1024)),
    cache         = list(
      tar = new.env(parent = emptyenv()), zip = new.env(parent = emptyenv()),
      mtl = new.env(parent = emptyenv())
    )
  )
}

#' Validar la forma de `lotes`, sin comparar todavía con las imágenes
#'
#' @noRd
validar_lotes <- function(lotes) {
  sirve <- length(lotes) > 0L && !anyNA(lotes) && (
    (is.logical(lotes) && length(lotes) == 1L) ||
      (is.numeric(lotes) && all(lotes >= 1 & lotes == round(lotes))) ||
      inherits(lotes, "Date") ||
      (is.character(lotes) && all(nzchar(trimws(lotes))))
  )
  if (!sirve) {
    detener(
      "No entend\u00ed el valor de 'lotes'.",
      paste0(
        "Usa TRUE para todas, o el n\u00famero, la fecha o el nombre de las im\u00e1genes que quieras: ",
        "lotes = c(1, 4), lotes = \"2025-03-08\"."
      )
    )
  }
  invisible(NULL)
}

#' Dejar la tabla de escenas con número y sin repetidas
#'
#' @noRd
preparar_tabla_lote <- function(tabla) {
  for (columna in c("mision", "grupo", "zona", "escena", "formato")) {
    tabla[[columna]] <- as.character(tabla[[columna]])
  }
  tabla <- tabla[!duplicated(tabla$escena), , drop = FALSE]
  n <- tabla$n
  if (!is.numeric(n) || anyNA(n) || anyDuplicated(n)) {
    tabla$n <- seq_len(nrow(tabla))
  }
  rownames(tabla) <- NULL
  tabla
}

#' Mostrar las imágenes disponibles para que la persona elija
#'
#' @return La tabla, sin cambios.
#' @noRd
mostrar_lista_lote <- function(tabla) {
  print(tabla[c("n", "fecha", "mision", "zona", "escena")], row.names = FALSE)
  informar(
    "Hay ", nrow(tabla), " im\u00e1genes y no se proces\u00f3 ninguna. Elige con el n\u00famero, la fecha o el nombre, ",
    "por ejemplo: lotes = ", tabla$n[1L], ". Con lotes = TRUE se procesan todas."
  )
  tabla
}

#' Quedarse con las imágenes pedidas en `lotes`
#'
#' @return `data.frame` con las filas elegidas, en el orden de la tabla.
#' @noRd
elegir_lotes <- function(tabla, lotes) {
  if (is.logical(lotes)) {
    return(tabla)
  }
  disponibles <- paste0(
    "Hay ", nrow(tabla), if (nrow(tabla) == 1L) " imagen" else " im\u00e1genes",
    ". Usa buscar_escenas() o lotes = FALSE para ver su n\u00famero, fecha y nombre."
  )
  no_esta <- function(que, cuales) {
    detener(paste0("No encontr\u00e9 ", que, ": ", paste(cuales, collapse = ", "), "."), disponibles)
  }

  if (is.numeric(lotes) && !inherits(lotes, "Date")) {
    faltan <- setdiff(lotes, tabla$n)
    if (length(faltan)) no_esta("la imagen n\u00famero", faltan)
    return(tabla[tabla$n %in% lotes, , drop = FALSE])
  }

  pedidos <- if (inherits(lotes, "Date")) format(lotes, "%Y-%m-%d") else trimws(lotes)
  sin_extension <- function(x) {
    tolower(sub("[.](SAFE|zip|tar|tgz|tar[.]gz)$", "", basename(x), ignore.case = TRUE))
  }
  fechas <- format(tabla$fecha, "%Y-%m-%d")
  elegida <- logical(nrow(tabla))
  faltan <- character(0)
  for (p in pedidos) {
    esta <- fechas == p | sin_extension(tabla$escena) == sin_extension(p) |
      sin_extension(tabla$ruta) == sin_extension(p)
    if (!any(esta)) faltan <- c(faltan, p)
    elegida <- elegida | esta
  }
  if (length(faltan)) {
    if (all(grepl("^[0-9/. -]+$", faltan))) {
      detener(
        paste0("No encontr\u00e9 im\u00e1genes con la fecha: ", paste(faltan, collapse = ", "), "."),
        paste0("Escribe las fechas como \"AAAA-MM-DD\", por ejemplo \"2025-03-08\". ", disponibles)
      )
    }
    no_esta("la imagen", faltan)
  }
  tabla[elegida, , drop = FALSE]
}

#' Detenerse si hay sensores que no se deben comparar entre sí
#'
#' @noRd
detener_si_mezcla_sensores <- function(tabla) {
  nombres <- c(
    TM = "Landsat 4 y 5", ETM = "Landsat 7", OLI = "Landsat 8 y 9", S2 = "Sentinel-2"
  )
  presentes <- names(nombres)[names(nombres) %in% tabla$grupo]
  if (length(presentes) < 2L) {
    return(invisible(NULL))
  }
  opciones <- vapply(presentes, function(g) {
    paste0("  ", nombres[[g]], ": lotes = ", texto_numeros(tabla$n[tabla$grupo == g]))
  }, character(1))
  n_landsat <- sum(presentes %in% c("TM", "ETM", "OLI"))
  lineas <- c(
    "Procesa cada grupo por separado:",
    opciones,
    if (n_landsat >= 2L) {
      "Para comparar varias fechas de Landsat con Landsat 7 ajustado, usa procesar_multitemp()."
    }
  )
  detener(
    paste0(
      "Hay im\u00e1genes de sensores distintos y sus valores no se deben comparar sin armonizarlos. ",
      "No se proces\u00f3 ninguna."
    ),
    paste(lineas, collapse = "\n")
  )
}

#' Escribir números como código de R, juntando los seguidos: `c(1:3, 7)`
#'
#' @noRd
texto_numeros <- function(n) {
  n <- sort(unique(n))
  tramo <- cumsum(c(TRUE, diff(n) != 1))
  partes <- vapply(split(n, tramo), function(t) {
    if (length(t) > 2L) paste0(t[1L], ":", t[length(t)]) else paste(t, collapse = ", ")
  }, character(1))
  texto <- paste(partes, collapse = ", ")
  if (length(n) > 1L && !(length(partes) == 1L && length(n) > 2L)) paste0("c(", texto, ")") else texto
}

#' Decir qué se va a procesar y cuánto puede ocupar
#'
#' @noRd
informar_antes_de_procesar <- function(tabla, plan) {
  n <- nrow(tabla)
  if (n > 1L) {
    informar(
      "Voy a procesar ", n, " im\u00e1genes, del ", format(min(tabla$fecha), "%Y-%m-%d"), " al ",
      format(max(tabla$fecha), "%Y-%m-%d"), "."
    )
  }
  s2 <- tabla$grupo[1L] == "S2"
  if (s2 && is.null(plan$zona$vect)) {
    informar(
      "Son im\u00e1genes Sentinel-2 completas, sin pol\u00edgono: con todos los \u00edndices, cada una necesita unos 6 GB libres ",
      "en el disco y puede tardar m\u00e1s de 10 minutos. Conviene usar un pol\u00edgono o pedir menos \u00edndices."
    )
  }
  if (is.null(plan$zona$vect) && plan$tabla$buffer_interno > 0) {
    informar("Sin pol\u00edgono no se aplica 'buffer_interno': no hay orilla que quitar.")
  }
  bandas <- plan$combinaciones[[1L]]
  if (s2 && isTRUE(attr(plan$combinaciones, "propia")) && "nir" %in% bandas &&
      !all(bandas %in% c("azul", "verde", "rojo", "nir"))) {
    informar(
      "En Sentinel-2 esta combinaci\u00f3n sale a 20 m, as\u00ed que 'nir' (B08) se cambia por 'nir_estrecho' (B8A)."
    )
  }
  invisible(NULL)
}

#' Procesar una tabla de escenas ya elegida y validada
#'
#' @param tabla Tabla de escenas preparada.
#' @param plan Lista de `validar_argumentos_procesar()` con `zona`.
#' @param escenas Argumento original recibido por la función exportada.
#' @param carpeta_salida Ruta de salida o `NULL`.
#' @param sobrescribir Lógico (`TRUE` o `FALSE`).
#' @param raiz Nombre de la carpeta raíz de índices (`"RES_INDICES"` o
#'   `"RES_MULTITEMP"`).
#' @return De forma invisible, una lista con `resumen` y `estado`.
#' @noRd
procesar_tabla <- function(tabla, plan, escenas, carpeta_salida, sobrescribir,
                           raiz = "RES_INDICES") {
  grupo <- tabla$grupo[1L]
  alcance <- informar_alcance_indices(plan$calculo, catalogo_indices(), tabla$grupo)
  plan$indices <- if (grupo == "S2") plan$calculo$seleccionados else alcance$indices_landsat
  if (!length(plan$indices)) {
    detener(
      paste0(paste(alcance$s2_por_nombre, collapse = " y "), " solo existe para Sentinel-2 y tus im\u00e1genes son Landsat."),
      "Indica al menos un \u00edndice disponible para Landsat; consulta indices()."
    )
  }
  informar_antes_de_procesar(tabla, plan)

  carpeta_nueva <- !is.null(carpeta_salida) && !dir.exists(trimws(carpeta_salida))
  if (!is.null(carpeta_salida)) {
    # Primero se crea: normalizePath() deja relativa una carpeta que no existe
    crear_carpeta_salida(trimws(carpeta_salida))
    carpeta_salida <- normalizePath(trimws(carpeta_salida), winslash = "/", mustWork = TRUE)
  }
  tareas <- preparar_tareas(tabla, plan$zona$sufijo, carpeta_salida, raiz = raiz)
  bases <- unique(vapply(tareas, `[[`, character(1), "base"))
  informar_restos_de_otra_sesion(tareas)

  on.exit(quitar_carpetas_vacias(c(
    file.path(bases, raiz), file.path(bases, "RES_COMPOSICIONES"),
    if (carpeta_nueva) carpeta_salida
  )), add = TRUE)

  hechas <- ejecutar_tareas(tareas, plan)
  estados <- vapply(hechas, `[[`, character(1), "estado")
  n_total <- length(tareas)

  if (all(estados == "error")) {
    if (n_total == 1L) detener(hechas[[1L]]$detalle)
    detener(
      paste0("No se pudo procesar ninguna de las ", n_total, " im\u00e1genes. La primera fall\u00f3 por esto:"),
      hechas[[1L]]$detalle
    )
  }

  resumen <- unir_resumenes(lapply(hechas, `[[`, "tabla"))
  estado <- tabla_de_estado(tareas, hechas)
  if (n_total > 1L) {
    guardar_tablas_lote(resumen, estado, carpeta_del_lote(bases, tareas, escenas, raiz = raiz))
    informar(texto_cierre_lote(estados))
  }
  informar_confianza_baja(resumen)
  avisar_pendientes(tareas, hechas, sobrescribir)

  class(resumen) <- c("diagnostico", "data.frame")
  invisible(list(resumen = resumen, estado = estado))
}

#' Preparar una tarea por imagen, con sus carpetas de salida
#'
#' @param tabla Imágenes elegidas.
#' @param sufijo Final del nombre de las carpetas, según el polígono.
#' @param carpeta_salida Ruta normalizada o `NULL`.
#' @param raiz Nombre de la carpeta raíz de índices.
#' @return Lista de tareas. Las que repiten carpeta llevan `error`.
#' @noRd
preparar_tareas <- function(tabla, sufijo, carpeta_salida, raiz = "RES_INDICES") {
  usadas <- character(0)
  lapply(seq_len(nrow(tabla)), function(i) {
    fila <- tabla[i, , drop = FALSE]
    base <- if (is.null(carpeta_salida)) dirname(fila$ruta) else carpeta_salida
    nombres <- nombres_salida_escena(fila, sufijo)
    dir_raiz <- file.path(base, raiz, fsep = "/")
    tarea <- list(
      fila    = fila,
      base    = base,
      raiz    = dir_raiz,
      prefijo = nombres$prefijo,
      indices = file.path(dir_raiz, nombres$subcarpeta, fsep = "/"),
      color   = file.path(base, "RES_COMPOSICIONES", nombres$subcarpeta, fsep = "/")
    )
    if (tarea$indices %in% usadas) {
      tarea$error <- paste0(
        "Otra de las im\u00e1genes tiene la misma fecha, misi\u00f3n y zona (", nombres$subcarpeta,
        "), y sus archivos se llamar\u00edan igual. Proc\u00e9sala aparte, con lotes = \"", fila$escena,
        "\" y otra 'carpeta_salida'."
      )
    }
    usadas <<- c(usadas, tarea$indices)
    tarea
  })
}

#' Informar de archivos provisionales que quedaron de una sesión interrumpida
#'
#' @noRd
informar_restos_de_otra_sesion <- function(tareas) {
  for (d in unique(vapply(tareas, `[[`, character(1), "raiz"))) {
    avisar_temporales_olvidados(d)
  }
  for (tarea in tareas) {
    avisar_temporales_olvidados(tarea$indices, patron = paste0("^([.]p_.*)?", tarea$prefijo, "_"))
  }
  invisible(NULL)
}

#' Borrar carpetas solo si están vacías
#'
#' @noRd
quitar_carpetas_vacias <- function(carpetas) {
  for (d in unique(carpetas)) {
    if (dir.exists(d) && !length(list.files(d, all.files = TRUE, no.. = TRUE))) {
      unlink(d, recursive = TRUE, force = TRUE)
    }
  }
  invisible(NULL)
}

#' Ejecutar todas las tareas, con uno o con varios núcleos
#'
#' @return Lista con el resultado de cada tarea, en el mismo orden.
#' @noRd
ejecutar_tareas <- function(tareas, plan) {
  n_total <- length(tareas)
  hechas <- vector("list", n_total)
  avance <- function(i) {
    paste0(i, " de ", n_total, " (", as.integer(round(100 * i / n_total)), " %): ", tareas[[i]]$fila$escena)
  }

  terminado <- FALSE
  on.exit({
    if (!terminado && n_total > 1L) {
      informar("Se interrumpi\u00f3. ", como_continuar(plan$sobrescribir))
    }
  }, add = TRUE)

  pendientes <- seq_len(n_total)
  nucleos <- min(plan$nucleos, n_total)
  if (nucleos > 1L) {
    cluster <- abrir_nucleos(nucleos)
    if (!is.null(cluster)) {
      # Si se interrumpe con Esc, cada proceso termina la imagen que tenía y se cierra
      on.exit(try(parallel::stopCluster(cluster), silent = TRUE), add = TRUE)
      plan_enviado <- plan
      plan_enviado$cache <- NULL
      plan_enviado$a_la_vez <- length(cluster)
      if (!is.null(plan$zona$vect)) {
        plan_enviado$zona$vect <- terra::wrap(plan$zona$vect)
      }
      while (length(pendientes)) {
        tanda <- utils::head(pendientes, length(cluster))
        informar(
          "Procesando al mismo tiempo ", length(tanda), " de ", n_total, ": ",
          paste(vapply(tareas[tanda], function(t) format(t$fila$fecha, "%Y-%m-%d"), character(1)), collapse = ", ")
        )
        res <- tryCatch(
          parallel::clusterApply(cluster, tareas[tanda], procesar_una_tarea, plan = plan_enviado),
          error = function(e) NULL
        )
        pendientes <- setdiff(pendientes, tanda)
        roto <- is.null(res)
        if (roto) {
          res <- lapply(tanda, function(i) resultado_de_tarea(
            "error",
            "Se cerr\u00f3 uno de los procesos de R, quiz\u00e1 por falta de memoria. Repite la instrucci\u00f3n con nucleos = 1."
          ))
        }
        for (k in seq_along(tanda)) {
          hechas[[tanda[k]]] <- res[[k]]
          informar("Imagen ", avance(tanda[k]))
          informar_resultado(res[[k]], n_total)
        }
        if (roto) {
          if (length(pendientes)) informar("Sigo con una imagen a la vez.")
          break
        }
      }
    }
  }

  for (i in pendientes) {
    informar("Procesando ", avance(i))
    hechas[[i]] <- procesar_una_tarea(tareas[[i]], plan)
    informar_resultado(hechas[[i]], n_total)
  }
  terminado <- TRUE
  hechas
}

#' Abrir procesos de R con el mismo paquete instalado
#'
#' @return Objeto `cluster`, o `NULL` si no se pudo; siempre dice por qué.
#' @noRd
abrir_nucleos <- function(nucleos) {
  hay <- parallel::detectCores()
  if (!is.na(hay) && nucleos > hay) {
    informar("Tu computadora tiene ", hay, " n\u00facleos; uso ", hay, ".")
    nucleos <- hay
  }
  if (nucleos < 2L) {
    return(NULL)
  }
  cluster <- tryCatch(suppressWarnings(parallel::makeCluster(nucleos)), error = function(e) NULL)
  motivo <- "no se pudieron abrir m\u00e1s procesos de R"
  if (!is.null(cluster)) {
    # Sin el entorno del paquete: el proceso nuevo todavía no sabe dónde está
    cargar <- function(rutas) {
      .libPaths(rutas)
      if (!requireNamespace("Respectrales", quietly = TRUE)) return("")
      normalizePath(getNamespaceInfo("Respectrales", "path"), winslash = "/", mustWork = FALSE)
    }
    environment(cargar) <- globalenv()
    carpetas <- tryCatch(
      unlist(parallel::clusterCall(cluster, cargar, .libPaths())),
      error = function(e) ""
    )
    # La carpeta y no solo la versión: puede haber otra copia instalada con el mismo número
    if (all(carpetas == carpeta_del_paquete())) {
      return(cluster)
    }
    try(parallel::stopCluster(cluster), silent = TRUE)
    motivo <- "los procesos nuevos de R no encontraron esta versi\u00f3n de Respectrales instalada"
  }
  informar("Sigo con una imagen a la vez: ", motivo, ".")
  NULL
}

#' Carpeta de la copia del paquete que está en uso
#'
#' @noRd
carpeta_del_paquete <- function() {
  normalizePath(getNamespaceInfo("Respectrales", "path"), winslash = "/", mustWork = FALSE)
}

#' Resultado de una tarea
#'
#' @param estado `"lista"`, `"ya estaba"`, `"incompleta"` o `"error"`.
#' @noRd
resultado_de_tarea <- function(estado, detalle = "", tabla = NULL,
                               avisos = character(0), segundos = NA_real_) {
  list(estado = estado, detalle = detalle, tabla = tabla, avisos = avisos, segundos = segundos)
}

#' Procesar una imagen sin dejar escapar errores
#'
#' Es lo que ejecuta cada núcleo, así que no usa nada de la sesión principal.
#'
#' @param tarea Elemento de `preparar_tareas()`.
#' @param plan Lista de `validar_argumentos_procesar()` con `indices` y `zona`.
#' @return Lista de `resultado_de_tarea()`.
#' @noRd
procesar_una_tarea <- function(tarea, plan) {
  antes <- .reparto_nucleos$a_la_vez
  on.exit(.reparto_nucleos$a_la_vez <- antes, add = TRUE)
  .reparto_nucleos$a_la_vez <- if (is.null(plan$a_la_vez)) 1L else plan$a_la_vez
  inicio <- proc.time()[["elapsed"]]
  avisos <- character(0)
  res <- if (!is.null(tarea$error)) {
    resultado_de_tarea("error", tarea$error)
  } else {
    withCallingHandlers(
      tryCatch(hacer_tarea(tarea, plan), error = function(e) {
        resultado_de_tarea("error", mensaje_para_usuario(e))
      }),
      warning = function(w) {
        avisos <<- c(avisos, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
  }
  res$avisos <- unique(avisos)
  res$segundos <- proc.time()[["elapsed"]] - inicio
  res
}

#' Texto de un error: el del paquete tal cual; el técnico, con una explicación
#'
#' @noRd
mensaje_para_usuario <- function(e) {
  if (is.null(conditionCall(e))) {
    return(conditionMessage(e))
  }
  paste0(
    "No se pudo leer la imagen o guardar sus resultados. Revisa que est\u00e9 completa, que siga en su carpeta y que haya espacio en el disco. ",
    "Detalle t\u00e9cnico: ", trimws(gsub("[\r\n]+", " ", conditionMessage(e)))
  )
}

#' Abrir, calcular, guardar e ilustrar una imagen
#'
#' @noRd
hacer_tarea <- function(tarea, plan) {
  if (!plan$sobrescribir) {
    detener_si_quedo_a_medias(tarea)
  }
  validar_largo_rutas(file.path(
    tarea$indices, "t_XXXX",
    paste0(".p_", strrep("X", 14L), tarea$prefijo, "_REFL_NEGATIVA_30m.tif.aux.xml"),
    fsep = "/"
  ))

  # Las bandas se cierran antes de salir, así que aquí sí se puede restaurar.
  previo_gzip <- unname(terra::getGDALconfig("CPL_VSIL_GZIP_WRITE_PROPERTIES"))[1L]
  terra::setGDALconfig("CPL_VSIL_GZIP_WRITE_PROPERTIES", "NO")
  esc <- NULL
  on.exit({
    esc <- NULL
    gc(verbose = FALSE)
    terra::setGDALconfig("CPL_VSIL_GZIP_WRITE_PROPERTIES", previo_gzip)
  }, add = TRUE)

  zona <- plan$zona
  if (inherits(zona$vect, "PackedSpatVector")) {
    zona$vect <- terra::unwrap(zona$vect)
  }
  cache <- plan$cache
  if (is.null(cache)) {
    cache <- list(
      tar = new.env(parent = emptyenv()), zip = new.env(parent = emptyenv()),
      mtl = new.env(parent = emptyenv())
    )
  }
  esc <- abrir_y_guardar_fila(
    fila = tarea$fila, pol_info = zona, guardar = FALSE, carpeta_salida = NULL,
    cache_tar = cache$tar, cache_zip = cache$zip, cache_mtl = cache$mtl
  )

  tabla <- if (!plan$sobrescribir) resumen_ya_guardado(esc, tarea, plan)
  ya_estaba <- !is.null(tabla)
  if (!ya_estaba) {
    tabla <- calcular_y_guardar(esc, tarea, plan)
  }

  faltan <- combinaciones_por_hacer(esc, tarea, plan)
  if (!length(faltan)) {
    return(resultado_de_tarea(if (ya_estaba) "ya estaba" else "lista", tabla = tabla))
  }
  fallo <- tryCatch({
    color <- combinar_una_escena(
      esc = esc, combinaciones = faltan, ocho_bits = plan$ocho_bits,
      dir_destino = tarea$color, prefijo = tarea$prefijo,
      sobrescribir = plan$sobrescribir, informar_ruta = TRUE, filas_bloque = 256L
    )
    sin_hacer <- setdiff(names(faltan), color$archivos$combinacion[color$archivos$tipo == "reflectancia"])
    color <- NULL
    if (length(sin_hacer)) paste0("No se cre\u00f3: ", paste(sin_hacer, collapse = ", "), ". Revisa los avisos.") else ""
  }, error = mensaje_para_usuario)
  if (nzchar(fallo)) {
    return(resultado_de_tarea(
      "incompleta", paste0("Los \u00edndices est\u00e1n guardados, pero fall\u00f3 la imagen de color. ", fallo), tabla
    ))
  }
  resultado_de_tarea(
    "lista", if (ya_estaba) "Los \u00edndices ya estaban; se agreg\u00f3 la imagen de color." else "", tabla
  )
}

#' Calcular los índices de una imagen, guardarlos y borrar los temporales
#'
#' @return Tabla de `guardar_resultados_escena()`.
#' @noRd
calcular_y_guardar <- function(esc, tarea, plan) {
  crear_carpeta_salida(tarea$raiz)
  temporal <- preparar_carpeta_temporal_calculo(tarea$raiz, avisar = FALSE)
  calculado <- NULL
  on.exit({
    # En Windows hay que soltar los mapas antes de borrar sus archivos
    calculado <- NULL
    gc(verbose = FALSE)
    unlink(temporal$dir_propia, recursive = TRUE, force = TRUE)
    if (!dir.exists(temporal$dir_propia)) {
      temporal$token$dir <- ""
      rm(list = temporal$dir_propia, envir = .registro_carpetas_temporales)
    }
  }, add = TRUE)

  argumentos <- plan$calculo
  argumentos$carpeta_temporal <- temporal$dir_propia
  calculado <- calcular_una_escena(
    esc              = esc,
    indices_esc      = plan$indices,
    args             = argumentos,
    cat              = catalogo_indices(),
    max_filas_bloque = 64L,
    dir_temporal     = temporal$dir_trabajo,
    lote_io          = new.env(parent = emptyenv())
  )
  guardar_resultados_escena(calculado, tarea$indices, tarea$prefijo, plan$sobrescribir, plan$tabla)
}

#' Detenerse si hay mapas sin la tabla que se guarda al final
#'
#' @noRd
detener_si_quedo_a_medias <- function(tarea) {
  hay <- list.files(tarea$indices, pattern = paste0("^", tarea$prefijo, "_"))
  if (length(hay) && !paste0(tarea$prefijo, "_resumen.csv") %in% hay) {
    detener(
      paste0("En ", tarea$indices, " hay archivos de un c\u00e1lculo que no termin\u00f3 o al que le falta su tabla. No se cambi\u00f3 nada."),
      paste0(
        "Borra esa carpeta, o repite con lotes = \"", tarea$fila$escena, "\" y sobrescribir = TRUE."
      )
    )
  }
  invisible(NULL)
}

#' Recuperar la tabla de una imagen ya procesada, si corresponde a lo pedido
#'
#' @return `data.frame` con las filas de los índices pedidos, o `NULL` si la
#'   imagen no se ha procesado. Si no corresponde, se detiene y dice qué difiere.
#' @noRd
resumen_ya_guardado <- function(esc, tarea, plan) {
  ruta <- file.path(tarea$indices, paste0(tarea$prefijo, "_resumen.csv"), fsep = "/")
  if (!file.exists(ruta)) {
    return(NULL)
  }
  tabla <- leer_resumen(ruta)
  difiere <- if (is.null(tabla)) {
    "su tabla se modific\u00f3 o es de otra versi\u00f3n del paquete"
  } else {
    diferencias_con_lo_pedido(tabla, esc, tarea, plan)
  }
  if (length(difiere)) {
    detener(
      paste0("Ya hay resultados en ", tarea$indices, ", pero ", paste(difiere, collapse = " y "), ". No se cambi\u00f3 nada."),
      "Usa otra 'carpeta_salida', o sobrescribir = TRUE para reemplazarlos."
    )
  }

  tabla <- tabla[tabla$indice %in% plan$indices, , drop = FALSE]
  # Excel puede cambiar la fecha o quitar el cero inicial de la zona
  tabla$fecha <- as.Date(esc$meta$fecha)
  tabla$mision <- as.character(esc$meta$mision)
  tabla$zona_imagen <- as.character(esc$meta$zona)
  tabla$archivo <- file.path(tarea$indices, tabla$archivo, fsep = "/")
  rownames(tabla) <- NULL
  tabla
}

#' Columnas del resumen que no son números
#'
#' @noRd
columnas_resumen <- function() {
  list(
    texto = c(
      "fecha", "mision", "escena", "zona_imagen", "zona", "indice", "confianza", "aviso", "archivo",
      "bandas", "conversion_reflectancia", "longitudes_fai_nm", "linea_base", "version_paquete",
      "cita_datos", "atribucion"
    ),
    logico = c("excluir_aerosol", "excluir_sin_clasificar", "conservar_sombras"),
    minimas = c(
      "resolucion_m", "media", "pixeles_validos", "buffer_interno", "min_pixeles_validos",
      "min_porcentaje_valido", "area_poligono_ha"
    )
  )
}

#' Columnas opcionales de armonización en el resumen
#'
#' @noRd
columnas_armonizacion_resumen <- function() {
  list(
    texto  = c("metodo_armonizacion", "coeficientes_armonizacion", "nota_armonizacion"),
    logico = "armonizado"
  )
}

#' Leer un `_resumen.csv` con los tipos de columna originales
#'
#' @return `data.frame`, o `NULL` si no tiene la forma esperada.
#' @noRd
leer_resumen <- function(ruta) {
  columnas <- columnas_resumen()
  armo_cols <- columnas_armonizacion_resumen()
  tabla <- tryCatch(
    suppressWarnings(utils::read.csv(
      ruta, colClasses = "character", na.strings = "", encoding = "UTF-8", check.names = FALSE
    )),
    error = function(e) NULL
  )
  if (is.null(tabla) || !nrow(tabla)) {
    return(NULL)
  }
  # La marca del inicio, que Excel necesita, queda pegada al primer nombre
  names(tabla)[1L] <- "fecha"
  if (!all(unlist(columnas) %in% names(tabla))) {
    return(NULL)
  }
  todas_armo <- c(armo_cols$texto, armo_cols$logico)
  hay_armo <- todas_armo %in% names(tabla)
  if (any(hay_armo) && !all(hay_armo)) {
    return(NULL)
  }
  texto_todas <- c(columnas$texto, armo_cols$texto)
  logico_todas <- c(columnas$logico, if (all(hay_armo)) armo_cols$logico)
  for (nombre in setdiff(names(tabla), texto_todas)) {
    tabla[[nombre]] <- if (nombre %in% logico_todas) {
      as.logical(tabla[[nombre]])
    } else {
      suppressWarnings(as.numeric(tabla[[nombre]]))
    }
  }
  if (anyNA(tabla[logico_todas]) || anyNA(tabla$resolucion_m)) {
    return(NULL)
  }
  tabla$resolucion_m <- as.integer(tabla$resolucion_m)
  tabla$aviso[is.na(tabla$aviso)] <- ""
  tabla
}

#' Comparar unos resultados guardados con lo que se pide ahora
#'
#' @return Vector con lo que difiere, en palabras; vacío si corresponde.
#' @noRd
diferencias_con_lo_pedido <- function(tabla, esc, tarea, plan) {
  s2 <- identical(esc$meta$grupo, "S2")
  igual <- function(columna, valor) {
    v <- unique(tabla[[columna]])
    length(v) == 1L && (identical(as.vector(v), valor) || isTRUE(all.equal(v, valor, tolerance = 1e-9)))
  }
  if (!igual("escena", esc$meta$escena)) {
    return(paste0("son de otra imagen con la misma fecha, misi\u00f3n y zona (", tabla$escena[1L], ")"))
  }

  difiere <- character(0)
  faltan <- setdiff(plan$indices, tabla$indice)
  if (length(faltan)) {
    difiere <- c(difiere, paste0("les falta ", paste(faltan, collapse = ", ")))
  }
  tabla <- tabla[tabla$indice %in% plan$indices, , drop = FALSE]
  if (!nrow(tabla)) {
    return(difiere)
  }

  resoluciones <- vapply(tabla$indice, function(nm) {
    if (!s2) return(30L)
    r <- as.integer(catalogo_indices()[[nm]]$res_s2)
    if (r == 10L && plan$calculo$nir == "B8A") 20L else r
  }, integer(1))
  armo_pedida <- plan$calculo$armonizacion
  tiene_armo <- !is.null(armo_pedida)
  cols_armo <- unlist(columnas_armonizacion_resumen(), use.names = FALSE)
  tiene_cols_armo <- tiene_armo && all(cols_armo %in% names(tabla))
  mismo_metodo <- tiene_cols_armo && igual("metodo_armonizacion", armo_pedida$metodo)
  mismo_agua <- TRUE
  if (tiene_cols_armo) {
    plan_esp <- plan_armonizacion(
      grupo          = as.character(esc$meta$grupo[1L]),
      indices        = plan$indices,
      metodo         = armo_pedida$metodo,
      armonizar_agua = armo_pedida$armonizar_agua
    )
    esp_armo <- plan_esp$armonizado[match(tabla$indice, plan_esp$indice)]
    mismo_agua <- identical(tabla$armonizado, esp_armo)
  }
  opciones <- c(
    if (!identical(tabla$resolucion_m, unname(resoluciones))) "nir",
    if (!igual("excluir_aerosol", plan$calculo$excluir_aerosol)) "excluir_aerosol",
    if (s2 && !igual("excluir_sin_clasificar", plan$calculo$excluir_sin_clasificar)) "excluir_sin_clasificar",
    if (s2 && !igual("conservar_sombras", plan$calculo$conservar_sombras)) "conservar_sombras",
    if (!is.null(esc$poligono) && !igual("buffer_interno", plan$tabla$buffer_interno)) "buffer_interno",
    if (!igual("min_pixeles_validos", plan$tabla$min_pixeles_validos)) "min_pixeles_validos",
    if (!igual("min_porcentaje_valido", plan$tabla$min_porcentaje_valido)) "min_porcentaje_valido",
    if (tiene_armo && !mismo_metodo) "metodo",
    if (tiene_cols_armo && !mismo_agua) "armonizar_agua"
  )
  if (length(opciones)) {
    difiere <- c(difiere, paste0("se calcularon con otro valor de ", paste(opciones, collapse = ", ")))
  }

  mapas <- file.path(tarea$indices, tabla$archivo, fsep = "/")
  if (!all(file.exists(mapas))) {
    return(c(difiere, "ya no est\u00e1n todos sus mapas"))
  }
  zonas <- if (is.null(esc$poligono)) "escena completa" else unique(as.character(esc$poligono$id_unidad))
  area <- if (is.null(esc$poligono)) NA_real_ else esc$meta$area_poligono_ha
  misma_zona <- setequal(tabla$zona, zonas) && igual("area_poligono_ha", area) &&
    misma_cuadricula(terra::rast(mapas[1L]), esc$refl[[paste0("r", tabla$resolucion_m[1L])]])
  if (!misma_zona) {
    difiere <- c(difiere, "son de otro pol\u00edgono")
  }
  difiere
}

#' Combinaciones de color que todavía no existen para una imagen
#'
#' @return Lista como la de `resolver_combinacion()`, quizá vacía.
#' @noRd
combinaciones_por_hacer <- function(esc, tarea, plan) {
  pedidas <- plan$combinaciones
  if (plan$sobrescribir || !length(pedidas)) {
    return(pedidas)
  }
  hecha <- vapply(names(pedidas), function(nombre) {
    detalle <- tryCatch(bandas_de_combinacion(pedidas[[nombre]], esc), error = function(e) NULL)
    if (is.null(detalle)) {
      return(FALSE)
    }
    rutas <- rutas_composicion(tarea$color, tarea$prefijo, nombre, detalle$resolucion)
    rutas <- rutas[c("reflectancia", if (plan$ocho_bits) "ocho_bits")]
    all(file.exists(rutas)) && all(vapply(rutas, function(ruta) {
      !is.null(abrir_si_coincide(ruta, esc$refl[[detalle$clave]], nombres_capas_composicion(detalle)))
    }, logical(1)))
  }, logical(1))
  pedidas[!hecha]
}

#' Decir en la consola cómo le fue a una imagen
#'
#' Con una sola imagen, el motivo de una falla y los avisos se dan al final como
#' error o advertencia de R; aquí no se repiten.
#'
#' @noRd
informar_resultado <- function(res, n_total) {
  unica <- n_total == 1L
  if (!unica || res$estado == "error") {
    for (a in res$avisos) informar("  Aviso: ", a)
  }
  if (unica && res$estado %in% c("error", "incompleta")) {
    return(invisible(NULL))
  }
  texto <- switch(res$estado,
    "lista"      = "  Lista.",
    "ya estaba"  = "  Ya estaba terminada; no se volvi\u00f3 a calcular.",
    "incompleta" = "  Incompleta.",
    "error"      = "  No se pudo procesar."
  )
  informar(texto, if (nzchar(res$detalle)) paste0(" ", res$detalle))
}

#' Juntar las tablas de varias imágenes, aunque no tengan las mismas columnas
#'
#' @noRd
unir_resumenes <- function(tablas) {
  tablas <- tablas[!vapply(tablas, is.null, logical(1))]
  columnas <- unique(unlist(lapply(tablas, names)))
  tablas <- lapply(tablas, function(t) {
    class(t) <- "data.frame"
    t[setdiff(columnas, names(t))] <- NA
    t[columnas]
  })
  tabla <- do.call(rbind, tablas)
  rownames(tabla) <- NULL
  tabla
}

#' Tabla con una fila por imagen y cómo le fue
#'
#' @noRd
tabla_de_estado <- function(tareas, hechas) {
  de_fila <- function(columna) {
    do.call(c, lapply(tareas, function(t) t$fila[[columna]]))
  }
  estado <- vapply(hechas, `[[`, character(1), "estado")
  data.frame(
    n           = de_fila("n"),
    fecha       = de_fila("fecha"),
    mision      = de_fila("mision"),
    zona_imagen = de_fila("zona"),
    escena      = de_fila("escena"),
    estado      = estado,
    detalle     = vapply(hechas, `[[`, character(1), "detalle"),
    avisos      = vapply(hechas, function(h) paste(h$avisos, collapse = " | "), character(1)),
    carpeta     = ifelse(estado == "error", "", vapply(tareas, `[[`, character(1), "indices")),
    minutos     = round(vapply(hechas, `[[`, numeric(1), "segundos") / 60, 2),
    stringsAsFactors = FALSE
  )
}

#' Carpeta donde van las dos tablas del lote
#'
#' @param bases Carpetas base distintas de las tareas.
#' @param escenas Argumento original.
#' @param raiz Nombre de la carpeta raíz de índices.
#' @return Ruta de la carpeta raíz (`RES_INDICES` o `RES_MULTITEMP`), nunca dentro de una escena.
#' @noRd
carpeta_del_lote <- function(bases, tareas, escenas, raiz = "RES_INDICES") {
  base <- bases[1L]
  if (length(bases) > 1L && is.character(escenas) && length(escenas) == 1L && dir.exists(trimws(escenas))) {
    dada <- normalizePath(trimws(escenas), winslash = "/", mustWork = TRUE)
    if (!dada %in% vapply(tareas, function(t) t$fila$ruta, character(1))) base <- dada
  }
  file.path(base, raiz, fsep = "/")
}

#' Guardar la tabla con todas las fechas y la de estado
#'
#' Un problema aquí no echa a perder los mapas ya guardados: solo se avisa.
#'
#' @noRd
guardar_tablas_lote <- function(resumen, estado, carpeta) {
  # Dentro de la carpeta, la ruta se escribe corta para que se pueda mover o compartir
  acortar <- function(rutas) {
    dentro <- startsWith(rutas, paste0(carpeta, "/"))
    ifelse(dentro, substring(rutas, nchar(carpeta) + 2L), rutas)
  }
  resumen$archivo <- acortar(resumen$archivo)
  estado$carpeta <- acortar(estado$carpeta)

  tryCatch({
    crear_carpeta_salida(carpeta)
    momento <- format(Sys.time(), "%Y%m%d_%H%M%S")
    tallo <- file.path(carpeta, paste0("lote_", momento), fsep = "/")
    k <- 1L
    while (any(file.exists(paste0(tallo, c("_resumen.csv", "_estado.csv"))))) {
      k <- k + 1L
      tallo <- file.path(carpeta, paste0("lote_", momento, "_", k), fsep = "/")
    }
    escribir_csv_excel(resumen, paste0(tallo, "_resumen.csv"))
    escribir_csv_excel(estado, paste0(tallo, "_estado.csv"))
    informar(
      "Tabla con todas las fechas: ", tallo, "_resumen.csv\n",
      "C\u00f3mo le fue a cada imagen: ", tallo, "_estado.csv"
    )
  }, error = function(e) {
    avisar(
      "Los mapas est\u00e1n guardados, pero no se pudieron guardar las tablas del lote en ", carpeta,
      ". Revisa que haya espacio y permiso para escribir ah\u00ed, y repite la instrucci\u00f3n."
    )
  })
  invisible(NULL)
}

#' Resumen final en una línea
#'
#' @noRd
texto_cierre_lote <- function(estados) {
  cuenta <- function(que, una, varias) {
    n <- sum(estados == que)
    if (n) paste0(n, " ", if (n == 1L) una else varias)
  }
  paste0("Termin\u00e9: ", paste(c(
    cuenta("lista", "lista", "listas"),
    cuenta("ya estaba", "ya estaba", "ya estaban"),
    cuenta("incompleta", "incompleta", "incompletas"),
    cuenta("error", "con error", "con error")
  ), collapse = ", "), ".")
}

#' Cómo hacer solo lo que falta
#'
#' @noRd
como_continuar <- function(sobrescribir) {
  if (sobrescribir) {
    "Con sobrescribir = TRUE se vuelven a hacer todas: usa 'lotes' para elegir solo las que faltan."
  } else {
    "Repite la misma instrucci\u00f3n y solo se har\u00e1n las que faltan."
  }
}

#' Advertir al final de lo que no quedó bien
#'
#' @noRd
avisar_pendientes <- function(tareas, hechas, sobrescribir) {
  if (length(hechas) == 1L) {
    for (a in hechas[[1L]]$avisos) avisar(a)
    if (hechas[[1L]]$estado == "incompleta") avisar(hechas[[1L]]$detalle)
    return(invisible(NULL))
  }
  mal <- vapply(hechas, function(h) h$estado %in% c("error", "incompleta"), logical(1))
  if (any(mal)) {
    fechas <- vapply(tareas[mal], function(t) format(t$fila$fecha, "%Y-%m-%d"), character(1))
    avisar(
      sum(mal), " de ", length(hechas), " im\u00e1genes ",
      if (sum(mal) == 1L) "no qued\u00f3 completa: " else "no quedaron completas: ", paste(fechas, collapse = ", "),
      ". La tabla de estado dice por qu\u00e9. ", como_continuar(sobrescribir)
    )
  }
  invisible(NULL)
}
