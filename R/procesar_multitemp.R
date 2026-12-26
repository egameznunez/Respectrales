#' Comparar varias fechas de Landsat con armonización de Landsat 7
#'
#' @param escenas Carpeta con las imágenes, rutas de archivos o la tabla de
#'   [buscar_escenas()]. Por defecto es la carpeta de trabajo de R.
#' @param poligono Zona de estudio opcional.
#' @param indices Índices espectrales a calcular (`"todos"` por defecto).
#' @param meses Meses del año a conservar (`NULL` usa todos).
#' @param metodo Método de armonización: `"jensen2026"` (por defecto),
#'   `"roy2016"` o `"ninguno"`.
#' @param armonizar_agua `FALSE` por defecto, o `"experimental"`.
#' @param carpeta_salida Carpeta donde se guarda `RES_MULTITEMP/`, o `NULL`.
#' @param sobrescribir `FALSE` por defecto; con `TRUE` reemplaza resultados.
#' @param ... Opciones adicionales: `lotes`, `nucleos`, `excluir_aerosol`,
#'   `buffer_interno`, `min_pixeles_validos` y `min_porcentaje_valido`.
#'
#' @return De forma invisible, una lista con `resumen` y `estado` (o la lista
#'   de imágenes si `lotes = FALSE` y hay varias).
#' @export
procesar_multitemp <- function(escenas = getwd(), poligono = NULL,
                               indices = "todos", meses = NULL,
                               metodo = "jensen2026", armonizar_agua = FALSE,
                               carpeta_salida = NULL, sobrescribir = FALSE, ...) {
  cfg <- validar_argumentos_multitemp(
    indices        = indices,
    meses          = meses,
    metodo         = metodo,
    armonizar_agua = armonizar_agua,
    carpeta_salida = carpeta_salida,
    sobrescribir   = sobrescribir,
    extra          = list(...)
  )
  plan <- cfg$plan
  lotes <- cfg$lotes

  plan$zona <- resolver_poligono_entrada(poligono)

  entrada <- resolver_entrada_escenas(
    escenas,
    cache_tar = plan$cache$tar, cache_zip = plan$cache$zip, cache_mtl = plan$cache$mtl
  )
  tabla <- preparar_tabla_lote(entrada$tabla)
  if (identical(lotes, FALSE) && nrow(tabla) > 1L) {
    return(invisible(mostrar_lista_lote(tabla)))
  }
  tabla <- elegir_lotes(tabla, lotes)
  tabla <- filtrar_por_meses(tabla, cfg$meses_num)
  detener_si_hay_sentinel2(tabla)

  emitir_avisos_multitemp(tabla, plan, metodo, armonizar_agua)

  procesar_tabla(
    tabla          = tabla,
    plan           = plan,
    escenas        = escenas,
    carpeta_salida = carpeta_salida,
    sobrescribir   = sobrescribir,
    raiz           = "RES_MULTITEMP"
  )
}
