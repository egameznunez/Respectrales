#' Validar el argumento `armonizar_agua` y su combinación con `metodo`
#'
#' @noRd
validar_armonizar_agua <- function(armonizar_agua, metodo) {
  if (identical(armonizar_agua, TRUE)) {
    detener(
      "El ajuste de agua es un experimento y puede borrar agua de tus mapas. No se calcul\u00f3 nada.",
      "Si quieres probarlo de todos modos, escribe armonizar_agua = \"experimental\"."
    )
  }
  if (!identical(armonizar_agua, FALSE) && !identical(armonizar_agua, "experimental")) {
    detener(
      "No entend\u00ed el valor de 'armonizar_agua'.",
      "D\u00e9jalo en FALSE."
    )
  }
  if (identical(armonizar_agua, "experimental") && identical(metodo, "ninguno")) {
    detener(
      "Pediste no ajustar nada (metodo = \"ninguno\") y tambi\u00e9n ajustar el agua.",
      "Quita una de las dos opciones."
    )
  }
  invisible(armonizar_agua)
}

#' Nombres canónicos en español de los doce meses
#'
#' @noRd
nombres_meses_es <- function() {
  c(
    "enero", "febrero", "marzo", "abril", "mayo", "junio",
    "julio", "agosto", "septiembre", "octubre", "noviembre", "diciembre"
  )
}

#' Formatear números de meses (1 a 12) en orden cronológico y en español
#'
#' @noRd
texto_meses_es <- function(nums) {
  nms <- nombres_meses_es()[sort(unique(as.integer(nums)))]
  n <- length(nms)
  if (n == 1L) {
    return(nms)
  }
  paste0(paste(nms[-n], collapse = ", "), " y ", nms[n])
}

#' Interpretar y validar el argumento `meses`
#'
#' @return `NULL` si `meses` es `NULL`, o un vector entero ordenado sin
#'   duplicados entre `1L` y `12L`.
#' @noRd
interpretar_meses <- function(meses) {
  if (is.null(meses)) {
    return(NULL)
  }
  mal <- function() {
    detener(
      "No entend\u00ed el valor de 'meses'.",
      "Usa n\u00fameros del 1 al 12 o nombres completos, por ejemplo: meses = c(\"febrero\", \"marzo\")."
    )
  }
  if (!length(meses) || anyNA(meses) || is.logical(meses) || inherits(meses, "Date") ||
      !(is.numeric(meses) || is.character(meses))) {
    mal()
  }

  if (is.numeric(meses)) {
    if (!all(is.finite(meses) & meses == round(meses) & meses >= 1 & meses <= 12)) {
      mal()
    }
    return(sort(unique(as.integer(meses))))
  }

  catalogo <- stats::setNames(1:12, nombres_meses_es())
  catalogo[["setiembre"]] <- 9L
  limpios <- tolower(trimws(meses))
  nums <- integer(length(limpios))

  for (i in seq_along(limpios)) {
    s <- limpios[[i]]
    if (!nzchar(s)) {
      mal()
    }
    if (s %in% names(catalogo)) {
      nums[[i]] <- catalogo[[s]]
    } else if (grepl("^[0-9]+$", s)) {
      val <- suppressWarnings(as.integer(s))
      if (is.na(val) || val < 1L || val > 12L) {
        mal()
      }
      nums[[i]] <- val
    } else {
      mal()
    }
  }

  sort(unique(nums))
}

#' Validar todos los argumentos de `procesar_multitemp()` antes de abrir imágenes
#'
#' @noRd
validar_argumentos_multitemp <- function(indices, meses, metodo, armonizar_agua,
                                         carpeta_salida, sobrescribir, extra) {
  validar_metodo_armonizacion(metodo)
  validar_armonizar_agua(armonizar_agua, metodo)
  meses_num <- interpretar_meses(meses)

  permitidos <- c(
    "lotes", "nucleos", "excluir_aerosol",
    "buffer_interno", "min_pixeles_validos", "min_porcentaje_valido"
  )
  nombres <- names(extra)
  if (length(extra) && (is.null(nombres) || !all(nombres %in% permitidos) || anyDuplicated(nombres))) {
    raros <- setdiff(nombres[nzchar(nombres)], permitidos)
    detener(
      if (length(raros)) {
        paste0("procesar_multitemp() no conoce el argumento '", raros[1L], "'.")
      } else {
        "procesar_multitemp() recibi\u00f3 una opci\u00f3n sin nombre o repetida."
      },
      paste0(
        "Las opciones adicionales son '", paste(permitidos, collapse = "', '"),
        "'. Escr\u00edbelas con su nombre, por ejemplo: buffer_interno = 1."
      )
    )
  }

  lotes <- if ("lotes" %in% nombres) extra[["lotes"]] else TRUE
  nucleos <- if ("nucleos" %in% nombres) extra[["nucleos"]] else 1
  extra_proc <- extra[setdiff(nombres, c("lotes", "nucleos"))]

  plan <- validar_argumentos_procesar(
    indices        = indices,
    combinacion    = NULL,
    nucleos        = nucleos,
    carpeta_salida = carpeta_salida,
    sobrescribir   = sobrescribir,
    extra          = extra_proc
  )
  validar_lotes(lotes)

  plan$calculo$armonizacion <- list(
    metodo         = metodo,
    armonizar_agua = identical(armonizar_agua, "experimental")
  )

  list(
    plan      = plan,
    lotes     = lotes,
    meses_num = meses_num
  )
}

#' Filtrar la tabla de escenas según los meses pedidos
#'
#' @noRd
filtrar_por_meses <- function(tabla, meses_num) {
  if (is.null(meses_num)) {
    return(tabla)
  }
  meses_tabla <- as.integer(format(tabla$fecha, "%m"))
  quedan <- tabla[meses_tabla %in% meses_num, , drop = FALSE]
  if (!nrow(quedan)) {
    detener(
      paste0("No hay im\u00e1genes de ", texto_meses_es(meses_num), "."),
      paste0("Las que hay son de ", texto_meses_es(meses_tabla), ".")
    )
  }

  n_antes <- nrow(tabla)
  n_quedan <- nrow(quedan)
  parte_total <- if (n_antes == 1L) "De 1 imagen, " else paste0("De ", n_antes, " im\u00e1genes, ")
  parte_quedan <- if (n_quedan == 1L) {
    "1 es de los meses que pediste."
  } else {
    paste0(n_quedan, " son de ", texto_meses_es(meses_num), ".")
  }
  informar(parte_total, parte_quedan)
  quedan
}

#' Detenerse si quedan escenas de Sentinel-2 después de `lotes` y `meses`
#'
#' @noRd
detener_si_hay_sentinel2 <- function(tabla) {
  es_s2 <- tabla$grupo == "S2"
  if (!any(es_s2)) {
    return(invisible(NULL))
  }
  solucion <- if (all(es_s2)) {
    "Usa procesar_escenas()."
  } else {
    paste0("Para usar solo las de Landsat: lotes = ", texto_numeros(tabla$n[!es_s2]))
  }
  detener(
    paste0(
      "Hay im\u00e1genes de Sentinel-2 y procesar_multitemp() es solo para Landsat: ",
      "el ajuste entre sat\u00e9lites no existe para Sentinel-2. No se proces\u00f3 ninguna."
    ),
    solucion
  )
}

#' Emitir una sola vez los mensajes y avisos propios de `procesar_multitemp()`
#'
#' @noRd
emitir_avisos_multitemp <- function(tabla, plan, metodo, armonizar_agua) {
  cat_idx <- catalogo_indices()
  sel <- plan$calculo$seleccionados
  es_landsat_idx <- vapply(cat_idx[sel], function(it) !is.null(it$bandas_landsat), logical(1))
  idx_landsat <- sel[es_landsat_idx]
  if (!length(idx_landsat)) {
    return(invisible(NULL))
  }

  grupos <- unique(as.character(tabla$grupo))
  hay_l7 <- "ETM" %in% grupos
  hay_tm <- "TM" %in% grupos
  es_exp <- identical(armonizar_agua, "experimental")

  plan_l7 <- if (hay_l7) plan_armonizacion("ETM", idx_landsat, metodo, es_exp) else NULL
  familias_l7 <- if (!is.null(plan_l7)) {
    vapply(cat_idx[plan_l7$indice], `[[`, character(1), "familia")
  } else {
    character(0)
  }
  agua_ajustada <- !is.null(plan_l7) && any(plan_l7$armonizado & familias_l7 == "agua")

  if (hay_l7 && metodo != "ninguno") {
    ajustados <- plan_l7$indice[plan_l7$armonizado]
    sin_ajuste <- plan_l7$indice[!plan_l7$armonizado]
    partes <- c(
      if (length(ajustados)) {
        paste0("Landsat 7 se ajusta con \"", metodo, "\" en: ", paste(ajustados, collapse = ", "), ".")
      },
      if (length(sin_ajuste)) {
        paste0(
          if (length(ajustados)) "Sin ajuste: " else "Landsat 7 se calcula sin ajuste en: ",
          paste(sin_ajuste, collapse = ", "), "."
        )
      }
    )
    if (length(partes)) {
      informar(paste(partes, collapse = " "))
    }
  }

  if (hay_tm && metodo != "ninguno") {
    avisar(
      "Landsat 4 y 5 se calculan sin ajuste. Al compararlos con otros Landsat, ",
      "parte de la diferencia puede venir del sensor y no del terreno."
    )
  }

  if (metodo == "ninguno" && length(grupos) > 1L) {
    avisar(
      "Con metodo = \"ninguno\" no se ajusta ninguna imagen. Al comparar sat\u00e9lites distintos, ",
      "parte de la diferencia puede venir del sensor y no del terreno."
    )
  }

  if (agua_ajustada) {
    avisar(
      "ATENCI\u00d3N: activaste un ajuste experimental de los \u00edndices de agua de Landsat 7. ",
      "Estos coeficientes no se hicieron para agua: en una imagen real, los p\u00edxeles de agua con NDWI mayor que 0 ",
      "bajaron de 54 % a 10 % (de 54 % a 1 % con \"roy2016\"). No uses estos mapas para medir agua ni para reportar ",
      "resultados. Comp\u00e1ralos siempre con los que no tienen ajuste. Si encuentras una forma mejor de ajustarlos, ",
      "comp\u00e1rtela en la p\u00e1gina del proyecto."
    )
  } else if (es_exp) {
    informar("No hay \u00edndices de agua de Landsat 7 que ajustar: armonizar_agua no tuvo efecto.")
  }

  zonas <- sort(unique(as.character(tabla$zona)))
  if (is.null(plan$zona$vect) && length(zonas) > 1L) {
    avisar(
      "Las im\u00e1genes son de zonas distintas (", paste(zonas, collapse = ", "),
      ") y no diste un pol\u00edgono: en la tabla quedan lugares diferentes. No compares esas filas entre s\u00ed."
    )
  }

  invisible(NULL)
}
