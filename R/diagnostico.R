#' Revisar los índices: estadísticas y avisos de confianza
#'
#' Resume cada índice en una tabla, con una fila por escena, zona e índice: la
#' media y otras estadísticas, cuántos píxeles sirvieron, por qué se excluyeron
#' los demás y un aviso cuando el resultado es poco confiable. Sirve para decidir
#' qué fechas y zonas usar. No cambia los mapas ni borra nada.
#'
#' **¿Cuándo dice que la confianza es baja?** Cuando la media se calculó con
#' menos de 30 píxeles o cuando menos del 50 % de la zona es válida. Son valores
#' de partida que puedes cambiar; no son una regla científica.
#'
#' **Píxeles ajustados.** Donde una banda tenía reflectancia negativa y se llevó
#' a 0, el índice queda en el mapa pero no entra en `media`, `desviacion`,
#' `minimo` ni `maximo`. La columna `media_con_ajustados` los incluye, para que
#' compares. Si las dos medias son muy distintas, revisa esa zona: suele pasar en
#' agua y en sombras.
#'
#' **Borde de la zona.** Los píxeles de la orilla mezclan lo de adentro con lo de
#' afuera. Con `buffer_interno = 1` se agregan las estadísticas sin esa orilla.
#' Conviene en lagos y presas; en canales angostos puede dejar la zona sin
#' píxeles.
#'
#' **Aerosol.** El aerosol (bruma, humo o polvo) no se quita, solo se informa. En
#' Landsat 8 y 9 hay dos avisos: para los índices de agua, si más del 50 % del
#' agua tiene aerosol alto; para los de vegetación y manglares, si más del 10 %
#' de la tierra lo tiene. En las demás misiones se da la media, el percentil 90
#' y el porcentaje mayor que 0.3. Son indicadores, no mediciones validadas.
#'
#' **Escena completa.** Sin polígono, el porcentaje válido se calcula sobre los
#' píxeles que tienen imagen, sin contar el borde vacío ni, en Landsat 7, las
#' franjas sin dato.
#'
#' @param indices Resultado de [calcular_indices()], completo o una parte.
#' @param buffer_interno Por defecto es `0`. Número de píxeles de la orilla que
#'   se quitan para calcular las estadísticas sin borde. No cambia el mapa. En
#'   Sentinel-2 un píxel puede medir 10 o 20 m; la columna `buffer_m` lo dice.
#' @param min_pixeles_validos Por defecto es `30`. Con menos píxeles en la media,
#'   la confianza es baja.
#' @param min_porcentaje_valido Por defecto es `50`. Con un porcentaje válido
#'   menor, la confianza es baja.
#'
#' @return Un `data.frame` de clase `"diagnostico"` con una fila por escena, zona
#'   e índice y estas columnas:
#'   - `fecha`, `mision`, `escena`, `zona_imagen` (path y row, o tesela), `zona`
#'     (el nombre de tu polígono, o `"escena completa"`), `indice` y
#'     `resolucion_m`.
#'   - `confianza` (`"suficiente"` o `"baja"`) y `aviso`, que explica por qué.
#'   - `media`, `desviacion`, `minimo`, `maximo` y `pixeles_media`: sin los
#'     píxeles ajustados. `media_con_ajustados`: con ellos.
#'   - `area_zona_ha`, `area_valida_ha`, `pixeles_zona`, `pixeles_validos` y
#'     `porcentaje_valido`.
#'   - `pixeles_ajustados`, `porcentaje_ajustados` y `negativos_sin_ajustar`
#'     (en EVI y FAI, que usan el valor original).
#'   - Píxeles excluidos, por motivo: `sin_dato`, `nube_sombra_nieve`,
#'     `saturado`, `aerosol_excluido`, `sin_clasificar_excluido`,
#'     `reflectancia_mayor_1`, `denominador_casi_cero` y `evi_fuera_de_rango`.
#'   - `sin_clasificar_conservado`: píxeles válidos que Sentinel-2 no supo
#'     clasificar (clase 7).
#'   - `buffer_interno`, `buffer_m`, `pixeles_sin_borde`, `media_sin_borde`,
#'     `desviacion_sin_borde`, `minimo_sin_borde` y `maximo_sin_borde`.
#'   - `aerosol_media`, `aerosol_p90` y `aerosol_mayor_03` (porcentaje) en
#'     Landsat 4, 5 y 7 y Sentinel-2; `aerosol_alto`, `aerosol_alto_agua`,
#'     `aerosol_alto_tierra` y `aerosol_alto_tierra_imagen` (porcentajes) en
#'     Landsat 8 y 9.
#'
#'   Lo que no aplica queda como `NA`.
#'
#' @seealso [calcular_indices()] para calcular los índices.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' zona <- leer_poligono("C:/proyecto/lagos.gpkg", campo_id = "nombre")
#' esc <- leer_escenas("C:/imagenes", poligono = zona)
#' res <- calcular_indices(esc, "agua")
#'
#' tabla <- diagnostico(res)
#' tabla
#'
#' # Solo lo confiable
#' tabla[tabla$confianza == "suficiente", c("fecha", "zona", "indice", "media")]
#'
#' # Sin la orilla de los lagos
#' diagnostico(res, buffer_interno = 1)
#' }
diagnostico <- function(indices, buffer_interno = 0, min_pixeles_validos = 30,
                        min_porcentaje_valido = 50) {
  if (missing(indices)) {
    detener_argumento_obligatorio(
      funcion   = "diagnostico",
      que_falta = "Falta indicar 'indices' (el resultado devuelto por calcular_indices()).",
      ejemplo   = "diagnostico(mis_indices)"
    )
  }
  lista <- validar_indices_calculados(indices, "diagnostico()")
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
  buffer_interno <- numero(buffer_interno, "buffer_interno", entero = TRUE)
  min_pixeles_validos <- numero(min_pixeles_validos, "min_pixeles_validos")
  min_porcentaje_valido <- numero(min_porcentaje_valido, "min_porcentaje_valido", 100)

  if (buffer_interno > 0 && any(vapply(lista, function(e) is.null(e$poligono), logical(1)))) {
    informar("En las escenas sin pol\u00edgono no se aplica 'buffer_interno': no hay orilla que quitar.")
  }

  n_total <- length(lista)
  partes <- vector("list", n_total)
  for (i in seq_len(n_total)) {
    id_esc <- lista[[i]]$meta$escena
    informar(
      "Revisando ", i, " de ", n_total, " (", as.integer(round(100 * i / n_total)), " %): ", id_esc
    )
    res_i <- tryCatch(
      diagnosticar_escena(lista[[i]], buffer_interno),
      error = function(e) {
        texto <- if (is.null(conditionCall(e))) {
          conditionMessage(e)
        } else {
          "no se pudieron leer sus archivos. Revisa que la imagen siga en su carpeta y vuelve a usar leer_escenas() y calcular_indices()."
        }
        if (n_total == 1L) {
          detener(paste0("No se pudo revisar la escena ", id_esc, ": ", texto))
        }
        avisar("No se pudo revisar la escena ", id_esc, ": ", texto)
        NULL
      }
    )
    if (!is.null(res_i)) partes[[i]] <- res_i
  }
  tabla <- do.call(rbind, partes)
  if (is.null(tabla)) {
    detener("No se pudo revisar ninguna escena.", "Revisa los avisos anteriores.")
  }

  tabla <- agregar_confianza(tabla, min_pixeles_validos, min_porcentaje_valido)
  rownames(tabla) <- NULL
  bajas <- sum(tabla$confianza == "baja")
  if (bajas > 0L) {
    informar(
      bajas, " de ", nrow(tabla), if (nrow(tabla) == 1L) " resultado tiene" else " resultados tienen",
      " confianza baja. La columna 'aviso' dice por qu\u00e9."
    )
  }
  class(tabla) <- c("diagnostico", "data.frame")
  tabla
}

#' Imprimir el resumen del diagnóstico
#'
#' Muestra las columnas principales y los avisos. La tabla completa se ve con
#' `View()` o `as.data.frame()`.
#'
#' @param x Tabla devuelta por [diagnostico()].
#' @param ... Argumentos adicionales (no se usan).
#'
#' @return Devuelve `x` de forma invisible.
#' @export
print.diagnostico <- function(x, ...) {
  principales <- c(
    "fecha", "mision", "zona", "indice", "resolucion_m", "media", "desviacion",
    "pixeles_media", "porcentaje_valido", "confianza"
  )
  if (!all(c(principales, "aviso") %in% names(x)) || !nrow(x)) {
    print(as.data.frame(x), ...)
    return(invisible(x))
  }
  corta <- as.data.frame(x)[principales]
  corta$media <- round(corta$media, 4)
  corta$desviacion <- round(corta$desviacion, 4)
  corta$porcentaje_valido <- round(corta$porcentaje_valido, 1)
  print(corta, row.names = FALSE)

  con_aviso <- which(nzchar(x$aviso))
  if (length(con_aviso)) {
    cat("\nAvisos:\n")
    clave <- paste(x$fecha, x$mision, x$zona, x$aviso, sep = "\r")[con_aviso]
    for (k in unique(clave)) {
      filas <- con_aviso[clave == k]
      f1 <- filas[1L]
      cat(
        "- ", format(x$fecha[f1], "%Y-%m-%d"), " ", x$mision[f1], ", ", x$zona[f1], " (",
        paste(x$indice[filas], collapse = ", "), "): ", x$aviso[f1], "\n",
        sep = ""
      )
    }
  }
  cat("\nTabla completa: View(res), con el nombre que le diste a tu resultado\n")
  invisible(x)
}
