#' Validar que un objeto venga de `calcular_indices()`
#'
#' @param indices Objeto recibido.
#' @param funcion Nombre de la función, para los mensajes.
#' @return Lista de objetos `"indices_escena"`.
#' @noRd
validar_indices_calculados <- function(indices, funcion) {
  if (inherits(indices, "indices_escena")) {
    indices <- list(indices)
  }
  sirve <- is.list(indices) && !is.data.frame(indices) && length(indices) > 0L &&
    all(vapply(indices, inherits, logical(1), what = "indices_escena"))
  if (!sirve) {
    detener(
      paste0(funcion, " necesita el resultado de calcular_indices()."),
      paste0(
        "Primero abre las im\u00e1genes con leer_escenas(), calcula con calcular_indices() y pasa ese resultado a ",
        funcion, "."
      )
    )
  }
  lista <- unclass(indices)
  for (e in lista) {
    if (any(vapply(c(e$indices, e$estado), puntero_terra_otra_sesion, logical(1)))) {
      detener(
        "Esos \u00edndices son de otra sesi\u00f3n de R y sus mapas temporales ya no existen.",
        "Vuelve a usar leer_escenas() y calcular_indices()."
      )
    }
  }
  lista
}

#' Validar los tres argumentos numéricos de `diagnostico()`
#'
#' @return Lista con los tres valores como números.
#' @noRd
validar_argumentos_diagnostico <- function(buffer_interno = 0,
                                           min_pixeles_validos = 30,
                                           min_porcentaje_valido = 50) {
  numero <- function(v, nombre, maximo = Inf, entero = FALSE) {
    if (!is.numeric(v) || length(v) != 1L || !is.finite(v) || v < 0 || v > maximo ||
        (entero && v != round(v))) {
      detener(
        paste0(
          "'", nombre, "' debe ser un solo n\u00famero ", if (entero) "entero ",
          if (is.finite(maximo)) paste0("de 0 a ", maximo) else "de 0 en adelante", "."
        ),
        paste0("Por ejemplo: ", nombre, " = ", formals(diagnostico)[[nombre]], ".")
      )
    }
    as.numeric(v)
  }
  list(
    buffer_interno        = numero(buffer_interno, "buffer_interno", entero = TRUE),
    min_pixeles_validos   = numero(min_pixeles_validos, "min_pixeles_validos"),
    min_porcentaje_valido = numero(min_porcentaje_valido, "min_porcentaje_valido", 100)
  )
}

#' Unir estadísticas de dos bloques (método de Chan)
#'
#' @param a,b Vectores con `n`, `media`, `m2`, `minimo` y `maximo`.
#' @noRd
unir_estadisticas <- function(a, b) {
  if (b[["n"]] == 0) return(a)
  if (a[["n"]] == 0) return(b)
  n <- a[["n"]] + b[["n"]]
  d <- b[["media"]] - a[["media"]]
  c(
    n      = n,
    media  = a[["media"]] + d * (b[["n"]] / n),
    m2     = a[["m2"]] + b[["m2"]] + d^2 * (a[["n"]] * b[["n"]] / n),
    minimo = min(a[["minimo"]], b[["minimo"]]),
    maximo = max(a[["maximo"]], b[["maximo"]])
  )
}

#' Estadísticas de un bloque de valores
#'
#' @noRd
estadisticas_bloque <- function(v = numeric(0)) {
  if (!length(v)) {
    return(c(n = 0, media = 0, m2 = 0, minimo = Inf, maximo = -Inf))
  }
  m <- mean(v)
  c(n = length(v), media = m, m2 = sum((v - m)^2), minimo = min(v), maximo = max(v))
}

#' Media, desviación, mínimo y máximo; `NA` si no hay píxeles
#'
#' La desviación divide entre n, como en los scripts originales.
#'
#' @noRd
resumen_estadisticas <- function(e) {
  if (e[["n"]] == 0) {
    return(c(n = 0, media = NA, desviacion = NA, minimo = NA, maximo = NA))
  }
  c(
    n = e[["n"]], media = e[["media"]], desviacion = sqrt(max(0, e[["m2"]] / e[["n"]])),
    minimo = e[["minimo"]], maximo = e[["maximo"]]
  )
}

#' Ventana de filas y columnas que cubre una zona, y su máscara
#'
#' @param r Ráster de referencia.
#' @param zona `SpatVector` con una zona, o `NULL` para toda la imagen.
#' @param buffer Píxeles de orilla que se quitan en `interior`.
#' @return Lista con `fila`, `nfilas`, `col`, `ncols`, `mascara` e `interior`
#'   (`SpatRaster` o `NULL`) y `archivos` temporales por borrar.
#' @noRd
ventana_de_zona <- function(r, zona, buffer = 0) {
  if (is.null(zona)) {
    return(list(
      fila = 1L, nfilas = terra::nrow(r), col = 1L, ncols = terra::ncol(r),
      mascara = NULL, interior = NULL, archivos = character(0)
    ))
  }
  e <- as.vector(terra::ext(zona))
  g <- as.vector(terra::ext(r))
  res <- terra::res(r)
  acotar <- function(v, n) as.integer(min(max(v, 1), n))
  col1 <- acotar(floor((e[[1L]] - g[[1L]]) / res[1L]), terra::ncol(r))
  col2 <- acotar(ceiling((e[[2L]] - g[[1L]]) / res[1L]) + 1, terra::ncol(r))
  fila1 <- acotar(floor((g[[4L]] - e[[4L]]) / res[2L]), terra::nrow(r))
  fila2 <- acotar(ceiling((g[[4L]] - e[[3L]]) / res[2L]) + 1, terra::nrow(r))

  plantilla <- terra::rast(
    nrows = fila2 - fila1 + 1L, ncols = col2 - col1 + 1L, nlyrs = 1L,
    xmin = g[[1L]] + (col1 - 1) * res[1L], xmax = g[[1L]] + col2 * res[1L],
    ymin = g[[4L]] - fila2 * res[2L], ymax = g[[4L]] - (fila1 - 1) * res[2L],
    crs = terra::crs(r)
  )
  archivo <- tempfile("zona_", fileext = ".tif")
  mascara <- escribir_mascara_poligono(zona, plantilla, archivo)
  interior <- NULL
  if (buffer > 0) {
    # Un pixel es interior si todos sus vecinos hasta 'buffer' estan dentro.
    # Fuera de la imagen se toma como orilla.
    archivo2 <- tempfile("interior_", fileext = ".tif")
    archivo <- c(archivo, archivo2)
    interior <- terra::focal(
      mascara, w = 2 * buffer + 1, fun = "min", fillvalue = 0,
      filename = archivo2, overwrite = TRUE,
      wopt = list(datatype = "INT1U", progress = 0)
    )
  }
  list(
    fila = fila1, nfilas = fila2 - fila1 + 1L, col = col1, ncols = col2 - col1 + 1L,
    mascara = mascara, interior = interior, archivos = archivo
  )
}

#' Leer de un ráster los píxeles que contienen los centros de otra cuadrícula
#'
#' Sirve para llevar la SCL de 20 m a 10 m sin crear archivos.
#'
#' @noRd
leer_en_cuadricula <- function(origen, r, filas, columnas) {
  fs <- terra::rowFromY(origen, terra::yFromRow(r, filas))
  cs <- terra::colFromX(origen, terra::xFromCol(r, columnas))
  salida <- matrix(NA_real_, length(filas), length(columnas))
  hay_f <- which(!is.na(fs))
  hay_c <- which(!is.na(cs))
  if (length(hay_f) && length(hay_c)) {
    f1 <- min(fs[hay_f])
    c1 <- min(cs[hay_c])
    nf <- max(fs[hay_f]) - f1 + 1
    nc <- max(cs[hay_c]) - c1 + 1
    m <- matrix(
      terra::readValues(origen, row = f1, nrows = nf, col = c1, ncols = nc, mat = FALSE),
      nrow = nf, byrow = TRUE
    )
    salida[hay_f, hay_c] <- m[fs[hay_f] - f1 + 1, cs[hay_c] - c1 + 1]
  }
  as.vector(t(salida))
}

#' Recorrer una ventana por bloques
#'
#' @param ventana Resultado de `ventana_de_zona()`.
#' @param rasters Lista de `SpatRaster` que se abren para lectura.
#' @param capas Número de capas que se leen, para calcular el tamaño del bloque.
#' @param hacer Función con `f0` (fila dentro de la ventana), `nf`, `dentro` e
#'   `interior` (lógicos).
#' @param etiqueta Texto del avance; solo se muestra en imágenes grandes.
#' @noRd
recorrer_ventana <- function(ventana, rasters, capas, hacer, etiqueta) {
  abiertos <- c(rasters, list(ventana$mascara), list(ventana$interior))
  abiertos <- abiertos[!vapply(abiertos, is.null, logical(1))]
  on.exit(for (r in abiertos) try(terra::readStop(r), silent = TRUE), add = TRUE)
  for (r in abiertos) terra::readStart(r)

  grande <- ventana$nfilas * ventana$ncols >= 4e6
  filas <- max(1L, as.integer(floor(6e6 / (ventana$ncols * capas))))
  ultimo <- 0L
  for (f0 in seq.int(1L, ventana$nfilas, by = filas)) {
    nf <- min(filas, ventana$nfilas - f0 + 1L)
    leer_mascara <- function(r) {
      if (is.null(r)) return(NULL)
      v <- terra::readValues(r, row = f0, nrows = nf, mat = FALSE)
      !is.na(v) & v == 1
    }
    dentro <- leer_mascara(ventana$mascara)
    if (is.null(dentro)) dentro <- rep(TRUE, nf * ventana$ncols)
    hacer(f0, nf, dentro, leer_mascara(ventana$interior))
    decil <- as.integer(floor(10 * (f0 + nf - 1) / ventana$nfilas))
    if (grande && decil > ultimo) {
      ultimo <- decil
      informar(etiqueta, ": ", decil * 10L, " %")
    }
  }
  invisible(NULL)
}

#' Diagnóstico de todas las zonas de una escena
#'
#' @param esc Objeto `"indices_escena"`.
#' @param buffer Píxeles de orilla.
#' @return `data.frame` sin las columnas `confianza` y `aviso` definitivas.
#' @noRd
diagnosticar_escena <- function(esc, buffer) {
  zonas <- list(NULL)
  nombres <- "escena completa"
  if (!is.null(esc$poligono)) {
    nombres <- unique(as.character(esc$poligono$id_unidad))
    zonas <- lapply(nombres, function(id) {
      esc$poligono[as.character(esc$poligono$id_unidad) == id, ]
    })
  }

  aerosol_imagen <- resumir_aerosol(esc, NULL)
  filas <- list()
  for (z in seq_along(zonas)) {
    zona <- zonas[[z]]
    aerosol <- if (is.null(zona)) aerosol_imagen else resumir_aerosol(esc, zona)
    area <- if (is.null(zona)) NA_real_ else sum(terra::expanse(zona, unit = "ha"))
    partes <- lapply(names(esc$indices), function(clave) {
      estadisticas_de_zona(esc, clave, zona, buffer)
    })
    tabla <- do.call(rbind, partes)
    tabla <- tabla[order(match(tabla$indice, names(catalogo_indices()))), , drop = FALSE]
    n <- nrow(tabla)
    filas[[z]] <- data.frame(
      fecha        = rep(as.Date(esc$meta$fecha), n),
      mision       = as.character(esc$meta$mision),
      escena       = as.character(esc$meta$escena),
      zona_imagen  = as.character(esc$meta$zona),
      zona         = nombres[z],
      indice       = tabla$indice,
      resolucion_m = tabla$resolucion_m,
      confianza    = "suficiente",
      aviso        = "",
      tabla[c("media", "desviacion", "minimo", "maximo", "pixeles_media", "media_con_ajustados")],
      area_zona_ha = area,
      tabla[setdiff(names(tabla), c(
        "indice", "resolucion_m", "media", "desviacion", "minimo", "maximo",
        "pixeles_media", "media_con_ajustados"
      ))],
      as.data.frame(aerosol[c(
        "aerosol_media", "aerosol_p90", "aerosol_mayor_03", "aerosol_alto",
        "aerosol_alto_agua", "aerosol_alto_tierra"
      )]),
      aerosol_alto_tierra_imagen = aerosol_imagen$aerosol_alto_tierra,
      aerosol_constante          = aerosol_imagen$constante,
      stringsAsFactors = FALSE, row.names = NULL
    )
  }
  do.call(rbind, filas)
}

#' Contar píxeles y calcular estadísticas de una zona en una resolución
#'
#' @param clave `"r10"`, `"r20"` o `"r30"`.
#' @return `data.frame` con una fila por índice.
#' @noRd
estadisticas_de_zona <- function(esc, clave, zona, buffer) {
  r <- esc$indices[[clave]]
  estado <- esc$estado[[clave]]
  indices <- names(r)
  k <- length(indices)
  scl <- if (identical(esc$meta$grupo, "S2")) esc$calidad else NULL
  buffer <- if (is.null(zona)) 0 else buffer

  ventana <- ventana_de_zona(r, zona, buffer)
  on.exit(unlink(ventana$archivos, force = TRUE), add = TRUE)

  conteo <- matrix(0, 24L, k)
  clase7 <- numeric(k)
  vacias <- function() rep(list(estadisticas_bloque()), k)
  sin_ajuste <- vacias()
  ajustados <- vacias()
  sin_borde <- vacias()
  columnas <- seq.int(ventana$col, length.out = ventana$ncols)

  recorrer_ventana(
    ventana, c(list(r, estado), if (!is.null(scl)) list(scl)), 2 * k,
    function(f0, nf, dentro, interior) {
      fila <- ventana$fila + f0 - 1L
      leer <- function(x) {
        terra::readValues(x, row = fila, nrows = nf, col = ventana$col, ncols = ventana$ncols, mat = TRUE)
      }
      valores <- leer(r)
      codigos <- leer(estado)
      es7 <- if (!is.null(scl)) {
        v <- leer_en_cuadricula(scl, r, seq.int(fila, length.out = nf), columnas)
        !is.na(v) & v == 7
      }
      for (j in seq_len(k)) {
        cod <- codigos[, j]
        v <- valores[, j]
        conteo[, j] <<- conteo[, j] + tabulate(cod[dentro] + 1L, 24L)
        normal <- dentro & (cod == 1 | cod == 3)
        sin_ajuste[[j]] <<- unir_estadisticas(sin_ajuste[[j]], estadisticas_bloque(v[normal]))
        ajustados[[j]] <<- unir_estadisticas(ajustados[[j]], estadisticas_bloque(v[dentro & cod == 2]))
        if (!is.null(interior)) {
          sin_borde[[j]] <<- unir_estadisticas(sin_borde[[j]], estadisticas_bloque(v[normal & interior]))
        }
        if (!is.null(es7)) {
          clase7[j] <<- clase7[j] + sum(es7 & dentro & cod >= 1 & cod <= 3)
        }
      }
    },
    paste0("Estad\u00edsticas a ", sub("r", "", clave), " m")
  )

  de <- function(codigo) conteo[codigo + 1L, ]
  lado <- terra::res(r)[1L]
  validos <- de(1) + de(2) + de(3)
  en_zona <- colSums(conteo) - de(0)
  base <- if (is.null(zona)) en_zona - de(11) else en_zona
  tabla_de <- function(lista) do.call(rbind, lapply(lista, resumen_estadisticas))
  s <- tabla_de(sin_ajuste)
  todos <- tabla_de(Map(unir_estadisticas, sin_ajuste, ajustados))
  b <- tabla_de(sin_borde)
  if (buffer == 0) b[] <- NA_real_

  data.frame(
    indice                    = indices,
    resolucion_m              = as.integer(round(lado)),
    media                     = s[, "media"],
    desviacion                = s[, "desviacion"],
    minimo                    = s[, "minimo"],
    maximo                    = s[, "maximo"],
    pixeles_media             = s[, "n"],
    media_con_ajustados       = todos[, "media"],
    area_valida_ha            = validos * lado^2 / 1e4,
    pixeles_zona              = en_zona,
    pixeles_validos           = validos,
    porcentaje_valido         = ifelse(base > 0, 100 * validos / base, NA_real_),
    pixeles_ajustados         = de(2),
    porcentaje_ajustados      = ifelse(validos > 0, 100 * de(2) / validos, NA_real_),
    negativos_sin_ajustar     = de(3),
    sin_dato                  = de(11),
    nube_sombra_nieve         = de(12),
    saturado                  = de(13),
    aerosol_excluido          = de(14),
    sin_clasificar_excluido   = de(15),
    reflectancia_mayor_1      = de(21),
    denominador_casi_cero     = de(22),
    evi_fuera_de_rango        = de(23),
    sin_clasificar_conservado = if (is.null(scl)) NA_real_ else clase7,
    buffer_interno            = buffer,
    buffer_m                  = buffer * lado,
    pixeles_sin_borde         = b[, "n"],
    media_sin_borde           = b[, "media"],
    desviacion_sin_borde      = b[, "desviacion"],
    minimo_sin_borde          = b[, "minimo"],
    maximo_sin_borde          = b[, "maximo"],
    stringsAsFactors = FALSE, row.names = NULL
  )
}

#' Píxeles que pasan la máscara de calidad de la escena
#'
#' @param qa Valores de QA_PIXEL (Landsat) o SCL (Sentinel-2).
#' @return Vector lógico sin `NA`.
#' @noRd
pasa_calidad <- function(qa, esc) {
  qa <- as.integer(qa)
  if (identical(esc$meta$grupo, "S2")) {
    return(qa %in% c(4L, 5L, 6L, 7L, if (isTRUE(esc$meta$calculo$conservar_sombras)) 2L))
  }
  # Relleno, nube dilatada, nube, sombra y nieve; en OLI, tambien cirro
  bits <- if (identical(esc$meta$grupo, "OLI")) 63L else 59L
  !is.na(qa) & bitwAnd(qa, bits) == 0L
}

#' Resumir el aerosol de una zona en los píxeles que pasan la máscara de calidad
#'
#' En Landsat 8 y 9 cuenta el aerosol alto (bits 6 y 7 de SR_QA_AEROSOL) en agua
#' y en tierra, según el bit de agua de QA_PIXEL. En las demás misiones da media,
#' percentil 90 y porcentaje mayor que 0.3.
#'
#' @param zona `SpatVector` o `NULL` para toda la imagen abierta.
#' @return Lista de porcentajes y valores, `NA` donde no aplica.
#' @noRd
resumir_aerosol <- function(esc, zona) {
  salida <- list(
    aerosol_media = NA_real_, aerosol_p90 = NA_real_, aerosol_mayor_03 = NA_real_,
    aerosol_alto = NA_real_, aerosol_alto_agua = NA_real_,
    aerosol_alto_tierra = NA_real_, constante = FALSE
  )
  if (is.null(esc$aerosol)) {
    return(salida)
  }
  grupo <- esc$meta$grupo
  oli <- identical(grupo, "OLI")
  s2 <- identical(grupo, "S2")

  ventana <- ventana_de_zona(esc$aerosol, zona)
  on.exit(unlink(ventana$archivos, force = TRUE), add = TRUE)
  n <- c(agua = 0, agua_alto = 0, tierra = 0, tierra_alto = 0)
  conteo <- numeric(65535L)
  suma <- 0
  mayor <- 0

  recorrer_ventana(
    ventana, list(esc$aerosol, esc$calidad), 2,
    function(f0, nf, dentro, interior) {
      leer <- function(x) {
        terra::readValues(
          x, row = ventana$fila + f0 - 1L, nrows = nf, col = ventana$col,
          ncols = ventana$ncols, mat = FALSE
        )
      }
      ae <- leer(esc$aerosol)
      qa <- as.integer(leer(esc$calidad))
      usar <- dentro & pasa_calidad(qa, esc) & !is.na(ae)
      if (!any(usar)) return(NULL)
      ae <- ae[usar]
      if (oli) {
        alto <- bitwAnd(as.integer(ae), 192L) == 192L
        agua <- bitwAnd(qa[usar], 128L) != 0L
        n <<- n + c(sum(agua), sum(agua & alto), sum(!agua), sum(!agua & alto))
      } else {
        # Se guardan en milesimas; se suma 1 para poder contar el 0
        conteo <<- conteo + tabulate(round(ae * 1000) + 1, 65535L)
        suma <<- suma + sum(ae)
        mayor <<- mayor + sum(ae > 0.3)
      }
    },
    "Aerosol"
  )

  pct <- function(parte, total) if (total > 0) 100 * parte / total else NA_real_
  if (oli) {
    salida$aerosol_alto <- pct(n[["agua_alto"]] + n[["tierra_alto"]], n[["agua"]] + n[["tierra"]])
    salida$aerosol_alto_agua <- pct(n[["agua_alto"]], n[["agua"]])
    salida$aerosol_alto_tierra <- pct(n[["tierra_alto"]], n[["tierra"]])
  } else if (sum(conteo) > 0) {
    salida$aerosol_media <- suma / sum(conteo)
    salida$aerosol_p90 <- percentil_desde_conteo(conteo, 0.9, 0.001, -0.001)
    salida$aerosol_mayor_03 <- pct(mayor, sum(conteo))
    salida$constante <- s2 && sum(conteo > 0) == 1L && sum(conteo) > 1
  }
  salida
}

#' Decidir la confianza de cada fila y escribir los avisos
#'
#' @return La tabla sin la columna interna `aerosol_constante`.
#' @noRd
agregar_confianza <- function(tabla, min_pixeles, min_porcentaje) {
  familia <- vapply(catalogo_indices(), `[[`, character(1), "familia")
  numero <- function(v) formatC(v, format = "f", digits = 1)
  motivos <- c(
    sin_dato = "falta de dato", nube_sombra_nieve = "nube, sombra o nieve",
    saturado = "p\u00edxeles saturados o defectuosos", aerosol_excluido = "aerosol alto",
    sin_clasificar_excluido = "p\u00edxeles sin clasificar",
    reflectancia_mayor_1 = "reflectancia mayor que 1",
    denominador_casi_cero = "denominador casi cero", evi_fuera_de_rango = "EVI fuera de -1 a 1"
  )

  for (i in seq_len(nrow(tabla))) {
    f <- tabla[i, ]
    baja <- character(0)
    notas <- character(0)
    if (f$pixeles_zona == 0) {
      baja <- paste0("la zona no contiene ning\u00fan centro de p\u00edxel de ", f$resolucion_m, " m")
    } else if (f$pixeles_validos == 0) {
      cuantos <- unlist(f[names(motivos)])
      baja <- paste0("sin p\u00edxeles v\u00e1lidos; el motivo m\u00e1s frecuente fue ", motivos[[which.max(cuantos)]])
    } else {
      if (f$pixeles_media < min_pixeles) {
        baja <- c(baja, paste0(
          "la media usa ", f$pixeles_media, if (f$pixeles_media == 1) " p\u00edxel" else " p\u00edxeles", " (m\u00ednimo ", min_pixeles, ")",
          if (f$pixeles_ajustados > 0) paste0("; otros ", f$pixeles_ajustados, " se ajustaron por reflectancia negativa")
        ))
      }
      if (!is.na(f$porcentaje_valido) && f$porcentaje_valido < min_porcentaje) {
        baja <- c(baja, paste0(
          "solo ", numero(f$porcentaje_valido), " % de la zona es v\u00e1lido (m\u00ednimo ", min_porcentaje, " %)"
        ))
      }
      if (!is.na(f$pixeles_sin_borde) && f$pixeles_sin_borde < min_pixeles) {
        baja <- c(baja, paste0(
          "sin la orilla quedan ", f$pixeles_sin_borde, " p\u00edxeles (m\u00ednimo ", min_pixeles, ")"
        ))
      }
    }

    if (identical(familia[[f$indice]], "agua")) {
      if (!is.na(f$aerosol_alto_agua) && f$aerosol_alto_agua > 50) {
        tierra <- f$aerosol_alto_tierra_imagen
        notas <- paste0(
          numero(f$aerosol_alto_agua), " % del agua tiene aerosol alto y ",
          if (is.na(tierra)) "no hay tierra despejada para comparar" else paste0(numero(tierra), " % de la tierra"),
          if (!is.na(tierra) && tierra < 10) {
            ": quiz\u00e1 es una limitaci\u00f3n del algoritmo, que sobre el agua estima el aerosol en vez de medirlo; interpreta con precauci\u00f3n"
          } else {
            ": quiz\u00e1 hay bruma o humo; conviene elegir otra fecha"
          }
        )
      }
    } else if (!is.na(f$aerosol_alto_tierra) && f$aerosol_alto_tierra > 10) {
      notas <- paste0(
        numero(f$aerosol_alto_tierra),
        " % de la tierra tiene aerosol alto: quiz\u00e1 hay bruma o humo; interpreta con precauci\u00f3n o prueba otra fecha"
      )
    }
    if (f$aerosol_constante) {
      notas <- c(notas, "el aerosol (AOT) tiene el mismo valor en toda la imagen abierta; puede ser un valor por defecto y no una medici\u00f3n")
    }

    if (length(baja)) tabla$confianza[i] <- "baja"
    frases <- c(baja, notas)
    if (length(frases)) {
      frases <- paste0(toupper(substr(frases, 1L, 1L)), substring(frases, 2L), ".")
      tabla$aviso[i] <- paste(frases, collapse = " ")
    }
  }
  tabla$aerosol_constante <- NULL
  redondear <- c(
    "porcentaje_valido", "porcentaje_ajustados", "aerosol_mayor_03", "aerosol_alto",
    "aerosol_alto_agua", "aerosol_alto_tierra", "aerosol_alto_tierra_imagen"
  )
  tabla[redondear] <- lapply(tabla[redondear], round, 2)
  tabla
}

#' Informar cuántas filas tienen confianza baja
#'
#' @noRd
informar_confianza_baja <- function(tabla) {
  bajas <- sum(tabla$confianza == "baja")
  if (bajas > 0L) {
    informar(
      bajas, " de ", nrow(tabla), if (nrow(tabla) == 1L) " resultado tiene" else " resultados tienen",
      " confianza baja. La columna 'aviso' dice por qu\u00e9."
    )
  }
  invisible(NULL)
}
