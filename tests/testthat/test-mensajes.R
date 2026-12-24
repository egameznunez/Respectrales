test_that("informar() emite un mensaje con el texto concatenado", {
  expect_message(
    res <- informar("Procesando ", 3, " escenas."),
    "^Procesando 3 escenas\\.\n$"
  )
  expect_null(res)
})

test_that("avisar() emite una advertencia sin mostrar la llamada", {
  expect_warning(
    res <- avisar("Quedan menos de ", 30, " p\u00edxeles v\u00e1lidos."),
    "^Quedan menos de 30 p\u00edxeles v\u00e1lidos\\.$"
  )
  expect_null(res)

  cond <- tryCatch(
    avisar("Aviso de prueba."),
    warning = function(w) w
  )
  expect_null(conditionCall(cond))
})

test_that("detener() combina problema y solucion sin mostrar la llamada", {
  expect_error(
    detener(
      "No encontr\u00e9 im\u00e1genes en C:/imagenes.",
      "Revisa que la carpeta tenga archivos .zip, .tar o carpetas .SAFE."
    ),
    paste0(
      "^No encontr\u00e9 im\u00e1genes en C:/imagenes\\. ",
      "Revisa que la carpeta tenga archivos \\.zip, \\.tar o carpetas \\.SAFE\\.$"
    )
  )

  cond <- tryCatch(
    detener("Algo sali\u00f3 mal.", "Intenta de nuevo."),
    error = function(e) e
  )
  expect_null(conditionCall(cond))
})

test_that("detener() agrega punto entre problema y solucion si falta", {
  expect_error(
    detener("La carpeta no existe", "Verifica la ruta e intenta de nuevo."),
    "^La carpeta no existe\\. Verifica la ruta e intenta de nuevo\\.$"
  )
})

test_that("detener() respeta signos de cierre distintos al punto", {
  expect_error(
    detener(
      "Falta el pol\u00edgono:",
      "Indica la ruta de un archivo .shp o .gpkg."
    ),
    "^Falta el pol\u00edgono: Indica la ruta de un archivo \\.shp o \\.gpkg\\.$"
  )
})

test_that("detener() funciona cuando solucion es NULL o vacia", {
  expect_error(
    detener("No se pudo leer el archivo.", NULL),
    "^No se pudo leer el archivo\\.$"
  )
  expect_error(
    detener("No se pudo leer el archivo.", "   "),
    "^No se pudo leer el archivo\\.$"
  )
})
