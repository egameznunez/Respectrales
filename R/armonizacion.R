#' Validar el nombre del método de armonización
#'
#' Verifica que `metodo` sea una cadena única entre `"jensen2026"`,
#' `"roy2016"` y `"ninguno"`. Si no lo es, detiene la ejecución con un
#' mensaje claro para el usuario.
#'
#' @param metodo Cadena con el método de armonización solicitado.
#'
#' @return Devuelve `metodo` de forma invisible si es válido.
#' @noRd
validar_metodo_armonizacion <- function(metodo) {
  metodos_validos <- c("jensen2026", "roy2016", "ninguno")
  if (!is.character(metodo) || length(metodo) != 1L || is.na(metodo) ||
      !(metodo %in% metodos_validos)) {
    detener(
      if (is.character(metodo) && length(metodo) == 1L && !is.na(metodo)) {
        paste0("No reconozco el m\u00e9todo de armonizaci\u00f3n \"", metodo, "\"")
      } else {
        "No reconozco el valor de 'metodo'"
      },
      "Elige \"jensen2026\", \"roy2016\" o \"ninguno\"."
    )
  }
  invisible(metodo)
}

#' Obtener coeficientes de armonización de Landsat 7 (ETM+) hacia Landsat 8/9 (OLI)
#'
#' Devuelve las tablas de coeficientes con precisión completa para ajustar
#' Landsat 7 hacia Landsat 8 y 9 según el método indicado. Nunca incluye
#' polinomios por banda ni la dirección inversa (`L8_to_L7`).
#'
#' @param metodo Cadena con el método: `"jensen2026"`, `"roy2016"` o
#'   `"ninguno"`.
#'
#' @return Lista con dos elementos con nombre: `indice` (polinomios cúbicos
#'   `b0`, `b1`, `b2`, `b3` sobre el índice) y `banda` (rectas `b0`, `b1` por
#'   banda).
#' @noRd
coeficientes_armonizacion <- function(metodo) {
  validar_metodo_armonizacion(metodo)

  if (metodo == "ninguno") {
    return(list(
      indice = list(),
      banda = list()
    ))
  }

  if (metodo == "jensen2026") {
    # Fuente: Jensen et al. 2026, DOI 10.1088/1748-9326/aec6b3, archivo
    # conus-coefficients.csv de landsat-harmonization.earth (CC BY 4.0),
    # direccion L7_to_L8. Polinomio cubico y = b0 + b1*x + b2*x^2 + b3*x^3.
    indice <- list(
      NDVI = c(
        b0 = 0.0054707061849370575,
        b1 = 1.2289337840639405,
        b2 = -0.3196664815824306,
        b3 = 0.05754890717804528
      ),
      EVI = c(
        b0 = 0.017392331910862424,
        b1 = 1.08119520651411,
        b2 = -0.1660103303647702,
        b3 = 0.027096608540091438
      )
    )

    # Fuente: Jensen et al. 2026, DOI 10.1088/1748-9326/aec6b3, archivo
    # conus-coefficients.csv de landsat-harmonization.earth (CC BY 4.0),
    # direccion L7_to_L8. Recta por banda y = b0 + b1*x.
    banda <- list(
      azul  = c(b0 = 0.0017970652445072899, b1 = 0.8837077885716829),
      verde = c(b0 = 0.005391496327775858,  b1 = 0.9138923526235012),
      rojo  = c(b0 = 0.0012672091502530791, b1 = 0.9386995665209721),
      nir   = c(b0 = 0.026380730396490026,  b1 = 0.9407437632945115),
      swir1 = c(b0 = 0.016745357953014794,  b1 = 0.9271375191173314)
    )

    return(list(
      indice = indice,
      banda = banda
    ))
  }

  # Fuente: Roy et al. 2016, DOI 10.1016/j.rse.2015.12.024, tabla 2,
  # reflectancia de superficie, regresion OLS (ETM+ hacia OLI). Recta y = b0 + b1*x.
  banda_roy <- list(
    azul  = c(b0 = 0.0003, b1 = 0.8474),
    verde = c(b0 = 0.0088, b1 = 0.8483),
    rojo  = c(b0 = 0.0061, b1 = 0.9047),
    nir   = c(b0 = 0.0412, b1 = 0.8462),
    swir1 = c(b0 = 0.0254, b1 = 0.8937)
  )

  list(
    indice = list(),
    banda = banda_roy
  )
}

#' Determinar si las bandas negativas se recortan a cero antes de armonizar
#'
#' Devuelve `FALSE` para `"FAI"` y `"EVI"` (que conservan reflectancias
#' negativas) y `TRUE` para los índices normalizados y `"SAVI"`.
#'
#' @param indice Sigla del índice espectral.
#'
#' @return Valor lógico escalar (`TRUE` o `FALSE`).
#' @noRd
recortar_bandas_indice <- function(indice) {
  !(indice %in% c("FAI", "EVI"))
}

#' Ajustar valores de un índice espectral mediante polinomio cúbico
#'
#' Aplica `y = b0 + b1*x + b2*x^2 + b3*x^3` únicamente donde `x >= 0`. Los
#' valores negativos permanecen sin cambio y `NA` sigue siendo `NA`. Extrae los
#' coeficientes con doble corchete para no heredar sus nombres en el resultado.
#'
#' @param x Vector numérico con valores del índice sin armonizar.
#' @param b Vector numérico nombrado con `b0`, `b1`, `b2` y `b3`.
#'
#' @return Vector numérico de la misma longitud que `x`.
#' @noRd
ajustar_indice <- function(x, b) {
  if (!is.numeric(b) || !all(c("b0", "b1", "b2", "b3") %in% names(b))) {
    detener(
      "Los coeficientes del polinomio de armonizaci\u00f3n est\u00e1n incompletos.",
      "Deben incluir b0, b1, b2 y b3."
    )
  }

  out <- as.double(x)
  if (!is.null(names(x))) {
    names(out) <- names(x)
  }

  b0 <- b[["b0"]]
  b1 <- b[["b1"]]
  b2 <- b[["b2"]]
  b3 <- b[["b3"]]

  ok <- !is.na(out) & (out >= 0)
  if (any(ok)) {
    xk <- out[ok]
    out[ok] <- b0 + b1 * xk + b2 * (xk^2) + b3 * (xk^3)
  }

  out
}

#' Ajustar reflectancias por banda mediante regresión lineal
#'
#' Aplica la recta `y = b0 + b1*x` a cada banda de una lista nombrada, buscando
#' los coeficientes siempre por el nombre de la banda (nunca por posición).
#' Cuando `recortar = TRUE`, los valores negativos se llevan a `0` antes de
#' aplicar la recta. Extrae `b0` y `b1` con doble corchete para que sus nombres
#' no pasen al resultado.
#'
#' @param b_p Lista nombrada de vectores numéricos de reflectancia por banda.
#' @param metodo Cadena con el método: `"jensen2026"`, `"roy2016"` o
#'   `"ninguno"`.
#' @param recortar Lógico (`TRUE` o `FALSE`). Si es `TRUE`, lleva valores `< 0`
#'   a `0` antes de aplicar la recta.
#'
#' @return Lista nombrada con la misma estructura y orden que `b_p`.
#' @noRd
ajustar_bandas <- function(b_p, metodo, recortar) {
  validar_metodo_armonizacion(metodo)

  if (!is.logical(recortar) || length(recortar) != 1L || is.na(recortar)) {
    detener("El argumento 'recortar' debe ser TRUE o FALSE.")
  }

  if (!is.list(b_p)) {
    detener("Las bandas a armonizar deben entregarse en una lista con nombres.")
  }

  if (length(b_p) == 0L) {
    return(b_p)
  }

  nombres <- names(b_p)
  if (is.null(nombres) || any(is.na(nombres)) || any(!nzchar(nombres))) {
    detener(
      "Todas las bandas a armonizar deben tener nombre (por ejemplo, \"nir\" o \"rojo\")."
    )
  }

  if (metodo == "ninguno") {
    out_ninguno <- lapply(b_p, function(v) {
      vd <- as.double(v)
      if (!is.null(names(v))) {
        names(vd) <- names(v)
      }
      vd
    })
    return(out_ninguno)
  }

  rectas <- coeficientes_armonizacion(metodo)$banda
  out <- vector("list", length(b_p))
  names(out) <- nombres

  for (i in seq_along(b_p)) {
    nm <- nombres[[i]]
    recta <- rectas[[nm]]
    if (is.null(recta)) {
      detener(
        paste0("No hay coeficientes de armonizaci\u00f3n para la banda \"", nm, "\"."),
        "Las bandas compatibles son \"azul\", \"verde\", \"rojo\", \"nir\" y \"swir1\"."
      )
    }

    v <- as.double(b_p[[i]])
    if (!is.null(names(b_p[[i]]))) {
      names(v) <- names(b_p[[i]])
    }

    if (recortar) {
      neg <- !is.na(v) & (v < 0)
      if (any(neg)) {
        v[neg] <- 0
      }
    }

    b0 <- recta[["b0"]]
    b1 <- recta[["b1"]]
    out[[i]] <- b0 + b1 * v
  }

  out
}

#' Resolver siglas de índices de Landsat conservando el orden solicitado
#'
#' Acepta siglas individuales (como `"NDVI"`, `"NDWI"`) o nombres de familia
#' (`"todos"`, `"todas"`, `"vegetacion"`, `"agua"`, `"manglares"`) y devuelve
#' las siglas compatibles con Landsat en el orden recibido.
#'
#' @param indices Vector de caracteres con siglas o familias.
#' @param cat Catálogo devuelto por `catalogo_indices()`.
#'
#' @return Vector de caracteres con siglas válidas para Landsat.
#' @noRd
resolver_indices_plan_armonizacion <- function(indices, cat) {
  if (!is.character(indices) || anyNA(indices) || any(!nzchar(trimws(indices)))) {
    detener(
      "El argumento 'indices' debe ser un vector de texto con siglas v\u00e1lidas.",
      "Por ejemplo: c(\"NDVI\", \"GNDVI\")."
    )
  }

  if (length(indices) == 0L) {
    return(character(0))
  }

  nombres_cat <- names(cat)
  es_landsat <- vapply(cat, function(it) !is.null(it$bandas_landsat), logical(1))
  nombres_landsat <- nombres_cat[es_landsat]
  mapa_siglas <- stats::setNames(nombres_cat, tolower(nombres_cat))
  familias_validas <- c("todos", "todas", "vegetacion", "agua", "manglares")

  claves <- normalizar_texto_clave(indices)
  acum <- character(0)

  for (i in seq_along(claves)) {
    cl <- claves[[i]]
    if (cl %in% familias_validas) {
      exp_fam <- indices_por_grupo(cl, cat = cat)
      exp_fam <- exp_fam[exp_fam %in% nombres_landsat]
      acum <- c(acum, exp_fam)
    } else if (cl %in% names(mapa_siglas)) {
      sigla <- unname(mapa_siglas[[cl]])
      if (!(sigla %in% nombres_landsat)) {
        detener(
          paste0("El \u00edndice \"", sigla, "\" es exclusivo de Sentinel-2."),
          "La armonizaci\u00f3n solo se aplica a \u00edndices disponibles en Landsat."
        )
      }
      acum <- c(acum, sigla)
    } else {
      detener(
        paste0("No existe el \u00edndice o familia \"", trimws(indices[[i]]), "\"."),
        "Consulta los \u00edndices disponibles con indices()."
      )
    }
  }

  if (any(claves %in% familias_validas)) {
    unique(acum)
  } else {
    acum
  }
}

#' Construir la tabla de decisión de armonización por índice
#'
#' Decide para cada índice solicitado si se armoniza, de qué forma (`"indice"`,
#' `"banda"` o `"ninguna"`) y con qué motivo explicativo, respetando el orden
#' recibido y la jerarquía de reglas de la armonización de Landsat.
#'
#' @param grupo Grupo de sensor Landsat: `"ETM"`, `"OLI"` o `"TM"`. Con
#'   Sentinel-2 se detiene con `detener()`.
#' @param indices Vector de caracteres con siglas de índices (o familias).
#' @param metodo Cadena con el método: `"jensen2026"`, `"roy2016"` o
#'   `"ninguno"`.
#' @param armonizar_agua Lógico (`TRUE` o `FALSE`) que indica si se activa el
#'   ajuste experimental por banda de los índices de agua.
#'
#' @return Un `data.frame` con las columnas `indice`, `forma`, `armonizado` y
#'   `motivo`.
#' @noRd
plan_armonizacion <- function(grupo, indices, metodo, armonizar_agua) {
  validar_metodo_armonizacion(metodo)

  if (!is.character(grupo) || length(grupo) != 1L || is.na(grupo) ||
      !nzchar(trimws(grupo))) {
    detener(
      "El argumento 'grupo' debe indicar el grupo de sensor Landsat.",
      "Usa \"ETM\", \"OLI\" o \"TM\"."
    )
  }

  grupo_norm <- toupper(trimws(grupo))
  if (grupo_norm %in% c("S2", "SENTINEL-2", "SENTINEL2", "MSI")) {
    detener(
      "Sentinel-2 no se armoniza.",
      "La armonizaci\u00f3n solo se aplica a escenas Landsat."
    )
  }

  if (!(grupo_norm %in% c("ETM", "OLI", "TM"))) {
    detener(
      paste0("El grupo de sensor \"", grupo, "\" no es compatible con la armonizaci\u00f3n."),
      "Usa escenas Landsat (\"TM\", \"ETM\" u \"OLI\")."
    )
  }

  if (!is.logical(armonizar_agua) || length(armonizar_agua) != 1L ||
      is.na(armonizar_agua)) {
    detener("El argumento 'armonizar_agua' debe ser TRUE o FALSE.")
  }

  cat <- catalogo_indices()
  siglas <- resolver_indices_plan_armonizacion(indices, cat = cat)
  n <- length(siglas)

  if (n == 0L) {
    return(data.frame(
      indice = character(0),
      forma = character(0),
      armonizado = logical(0),
      motivo = character(0),
      stringsAsFactors = FALSE
    ))
  }

  forma <- character(n)
  armonizado <- logical(n)
  motivo <- character(n)

  for (i in seq_len(n)) {
    sigla <- siglas[[i]]
    familia <- cat[[sigla]]$familia

    if (metodo == "ninguno") {
      forma[[i]] <- "ninguna"
      armonizado[[i]] <- FALSE
      motivo[[i]] <- "No se pidi\u00f3 armonizar"
    } else if (grupo_norm == "OLI") {
      forma[[i]] <- "ninguna"
      armonizado[[i]] <- FALSE
      motivo[[i]] <- "Landsat 8 y 9 son la referencia"
    } else if (grupo_norm == "TM") {
      forma[[i]] <- "ninguna"
      armonizado[[i]] <- FALSE
      motivo[[i]] <- "Landsat 4 y 5 no se armonizan"
    } else if (familia == "manglares") {
      forma[[i]] <- "ninguna"
      armonizado[[i]] <- FALSE
      motivo[[i]] <- "Los \u00edndices de manglares no se armonizan"
    } else if (familia == "agua" && !armonizar_agua) {
      forma[[i]] <- "ninguna"
      armonizado[[i]] <- FALSE
      motivo[[i]] <- "Los \u00edndices de agua no se armonizan"
    } else if (familia == "agua" && armonizar_agua) {
      forma[[i]] <- "banda"
      armonizado[[i]] <- TRUE
      motivo[[i]] <- "Ajuste experimental: puede borrar agua del mapa"
    } else if (sigla %in% c("GNDVI", "SAVI", "NDMI")) {
      forma[[i]] <- "banda"
      armonizado[[i]] <- TRUE
      motivo[[i]] <- "Ajustado por banda; sin validaci\u00f3n publicada"
    } else if (sigla %in% c("NDVI", "EVI") && metodo == "jensen2026") {
      forma[[i]] <- "indice"
      armonizado[[i]] <- TRUE
      motivo[[i]] <- "Ajustado sobre el \u00edndice"
    } else {
      forma[[i]] <- "banda"
      armonizado[[i]] <- TRUE
      motivo[[i]] <- "Ajustado por banda"
    }
  }

  data.frame(
    indice = siglas,
    forma = forma,
    armonizado = armonizado,
    motivo = motivo,
    stringsAsFactors = FALSE
  )
}

#' Preparar el plan y los coeficientes usados para armonizar una escena
#'
#' Valida `args$armonizacion`, construye la tabla de decisión con
#' `plan_armonizacion()` y filtra los coeficientes efectivamente empleados por
#' los índices que se armonizan en la escena.
#'
#' @param cfg_armo Lista con `metodo` y `armonizar_agua`.
#' @param grupo Grupo de sensor de la escena (`"ETM"`, `"OLI"`, `"TM"` o `"S2"`).
#' @param indices_esc Vector de siglas de índices a calcular en la escena.
#' @param cat Catálogo devuelto por `catalogo_indices()`.
#'
#' @return Lista interna con `metodo`, `armonizar_agua`, `formas`, `coef_todos`,
#'   `long_oli` y `meta` (para guardar en `meta$calculo$armonizacion`).
#' @noRd
preparar_armonizacion_escena <- function(cfg_armo, grupo, indices_esc, cat) {
  if (!is.list(cfg_armo)) {
    detener(
      "La opci\u00f3n 'armonizacion' debe ser NULL o una lista con 'metodo' y 'armonizar_agua'."
    )
  }

  metodo <- cfg_armo$metodo
  armonizar_agua <- cfg_armo$armonizar_agua

  tabla_plan <- plan_armonizacion(
    grupo          = grupo,
    indices        = indices_esc,
    metodo         = metodo,
    armonizar_agua = armonizar_agua
  )

  coef_todos <- coeficientes_armonizacion(metodo)

  idx_por_indice <- tabla_plan$indice[tabla_plan$armonizado & tabla_plan$forma == "indice"]
  idx_por_banda  <- tabla_plan$indice[tabla_plan$armonizado & tabla_plan$forma == "banda"]

  coef_indice_usados <- if (length(idx_por_indice) > 0L) {
    coef_todos$indice[idx_por_indice]
  } else {
    list()
  }

  coef_banda_usados <- if (length(idx_por_banda) > 0L) {
    bandas_usadas <- unique(unlist(
      lapply(idx_por_banda, function(nm) cat[[nm]]$bandas_landsat),
      use.names = FALSE
    ))
    orden_bandas <- names(coef_todos$banda)[names(coef_todos$banda) %in% bandas_usadas]
    coef_todos$banda[orden_bandas]
  } else {
    list()
  }

  list(
    metodo         = metodo,
    armonizar_agua = armonizar_agua,
    formas         = stats::setNames(tabla_plan$forma, tabla_plan$indice),
    coef_todos     = coef_todos,
    long_oli       = longitudes_landsat("OLI"),
    meta           = list(
      metodo         = metodo,
      armonizar_agua = armonizar_agua,
      plan           = tabla_plan,
      coeficientes   = list(
        indice = coef_indice_usados,
        banda  = coef_banda_usados
      )
    )
  )
}
