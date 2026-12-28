#' Revisar los índices: estadísticas y avisos de confianza
#'
#' Resume cada índice en una tabla, con una fila por escena, zona e índice: la media
#' y otras estadísticas, cuántos píxeles sirvieron, por qué se excluyeron los demás y
#' un aviso cuando el resultado es poco confiable. Sirve para decidir qué fechas y
#' zonas usar. No cambia los mapas ni borra archivos.
#'
#' La confianza se considera baja cuando la media se calculó con menos de 30 píxeles
#' o cuando menos del 50 % de la zona es válida. Ambos son valores de partida que
#' pueden modificarse, no una regla científica.
#'
#' Sin polígono, el porcentaje válido se calcula sobre los píxeles que tienen imagen,
#' sin contar el borde vacío ni, en Landsat 7, las franjas sin dato. Con polígono, esas
#' franjas cuentan como parte de la zona y reducen el porcentaje.
#'
#' La desviación estándar es poblacional, es decir, se divide entre el número de
#' píxeles (n) y no entre n - 1.
#'
#' @section Píxeles ajustados:
#'
#' Donde una banda tenía reflectancia negativa y se llevó a 0, el índice se conserva
#' en el mapa, pero no entra en `media`, `desviacion`, `minimo` ni `maximo`. La
#' columna `media_con_ajustados` sí los incluye, con el fin de comparar ambos
#' valores. Si las dos medias son muy distintas, conviene revisar esa zona; esto suele
#' ocurrir en agua y en sombras.
#'
#' En `EVI` y `FAI` las bandas negativas conservan su valor original (código 3), por lo
#' que esos píxeles sí entran en las estadísticas.
#'
#' @section Borde de la zona:
#'
#' Los píxeles de la orilla mezclan la señal de adentro con la de afuera. Con
#' `buffer_interno = 1` se agregan las estadísticas sin esa orilla. La orilla se quita
#' en el ráster, sin modificar el polígono: un píxel se conserva si todos sus vecinos,
#' hasta `buffer_interno` píxeles en cualquier dirección, están en la zona. Conviene
#' utilizarlo en lagos y presas; sin embargo, en canales angostos puede dejar la zona
#' sin píxeles.
#'
#' @section Aerosol:
#'
#' El aerosol (bruma, humo o polvo) no se quita, únicamente se informa. En Landsat 8 y
#' 9 hay dos avisos: i) para los índices de agua, si más del 50 % del agua tiene
#' aerosol alto, y ii) para los de vegetación y manglares, si más del 10 % de la
#' tierra lo tiene. En las demás misiones se reportan la media, el percentil 90 y el
#' porcentaje mayor que 0.3. Son indicadores, no mediciones validadas.
#'
#' @param indices Resultado de [calcular_indices()], completo o una parte.
#' @param buffer_interno Por defecto es `0`. Número de píxeles de la orilla que se
#'   quitan para calcular las estadísticas sin borde. No cambia el mapa. En
#'   Sentinel-2 un píxel puede medir 10 o 20 m, lo cual se indica en la columna
#'   `buffer_m`.
#' @param min_pixeles_validos Por defecto es `30`. Con menos píxeles en la media, la
#'   confianza es baja.
#' @param min_porcentaje_valido Por defecto es `50`. Con un porcentaje válido menor,
#'   la confianza es baja.
#'
#' @return Un `data.frame` de clase `"diagnostico"` con una fila por escena, zona e
#'   índice. Lo que no aplica queda como `NA`. Las columnas son:
#'   \item{fecha, mision, escena, indice, resolucion_m}{Datos de la imagen y del
#'   índice.}
#'   \item{zona_imagen}{Path y row, o tesela. En [buscar_escenas()] esta columna se
#'   llama `zona`.}
#'   \item{zona}{Nombre del polígono, o `"escena completa"`.}
#'   \item{confianza, aviso}{`"suficiente"` o `"baja"`, y el motivo.}
#'   \item{media, desviacion, minimo, maximo, pixeles_media}{Estadísticas sin los
#'   píxeles ajustados.}
#'   \item{media_con_ajustados}{Media que incluye los píxeles ajustados.}
#'   \item{area_zona_ha, area_valida_ha}{Superficie de la zona y superficie válida, en
#'   hectáreas.}
#'   \item{pixeles_zona, pixeles_validos, porcentaje_valido}{Píxeles de la zona,
#'   píxeles válidos y su porcentaje.}
#'   \item{pixeles_ajustados, porcentaje_ajustados}{Píxeles con alguna banda negativa
#'   llevada a 0.}
#'   \item{negativos_sin_ajustar}{Píxeles con bandas negativas en `EVI` y `FAI`, que
#'   usan el valor original y entran en la media.}
#'   \item{sin_dato, nube_sombra_nieve, saturado}{Píxeles excluidos por falta de dato,
#'   por nube, sombra o nieve, y por saturación.}
#'   \item{aerosol_excluido, sin_clasificar_excluido}{Píxeles excluidos con
#'   `excluir_aerosol` y con `excluir_sin_clasificar`.}
#'   \item{reflectancia_mayor_1, denominador_casi_cero, evi_fuera_de_rango}{Píxeles
#'   excluidos por el valor de la reflectancia o del índice.}
#'   \item{sin_clasificar_conservado}{Píxeles válidos que Sentinel-2 no clasificó
#'   (clase 7).}
#'   \item{buffer_interno, buffer_m, pixeles_sin_borde}{Orilla que se quitó, en píxeles
#'   y en metros, y píxeles que quedaron.}
#'   \item{media_sin_borde, desviacion_sin_borde}{Media y desviación sin la orilla.}
#'   \item{minimo_sin_borde, maximo_sin_borde}{Valores extremos sin la orilla.}
#'   \item{aerosol_media, aerosol_p90, aerosol_mayor_03}{Aerosol en Landsat 4, 5 y 7
#'   y Sentinel-2; la última es un porcentaje.}
#'   \item{aerosol_alto, aerosol_alto_agua}{Porcentaje de aerosol alto en la zona y en
#'   el agua, en Landsat 8 y 9.}
#'   \item{aerosol_alto_tierra, aerosol_alto_tierra_imagen}{Porcentaje de aerosol alto
#'   en la tierra de la zona y de la imagen, en Landsat 8 y 9.}
#'
#' @seealso [calcular_indices()] para calcular los índices.
#'
#' @export
#'
#' @examples
#' # Imágenes de ejemplo que vienen con el paquete
#' carpeta <- system.file("ejemplos", package = "Respectrales")
#' zonas <- leer_poligono(file.path(carpeta, "zonas.gpkg"), campo_id = "nombre")
#' tabla <- buscar_escenas(carpeta, sensor = "landsat", fecha_inicio = "2020-01-01")
#' esc <- leer_escenas(tabla, poligono = zonas)
#' res <- calcular_indices(esc, "MNDWI")
#'
#' # Una fila por fecha, zona e índice
#' tabla <- diagnostico(res)
#' tabla
#'
#' # Píxeles excluidos por nube o sombra
#' tabla[, c("fecha", "zona", "nube_sombra_nieve", "porcentaje_valido")]
#'
#' # Con al menos 90 % de la zona válida
#' estricta <- diagnostico(res, min_porcentaje_valido = 90)
#' estricta$aviso
#'
#' # Sin la orilla de cada zona
#' sin_borde <- diagnostico(res, buffer_interno = 1)
#' sin_borde[, c("fecha", "zona", "media", "media_sin_borde")]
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
  opciones <- validar_argumentos_diagnostico(
    buffer_interno, min_pixeles_validos, min_porcentaje_valido
  )
  buffer_interno <- opciones$buffer_interno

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

  tabla <- agregar_confianza(
    tabla, opciones$min_pixeles_validos, opciones$min_porcentaje_valido
  )
  rownames(tabla) <- NULL
  informar_confianza_baja(tabla)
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
  cat("\nTabla completa: View(mi_tabla), donde mi_tabla es el nombre que le diste a tu resultado\n")
  invisible(x)
}
