testthat::test_that("los n\u00facleos para comprimir se reparten y dejan uno libre", {
  testthat::expect_identical(hilos_para_comprimir(NA, 1L), 1L)
  testthat::expect_identical(hilos_para_comprimir(1L, 1L), 1L)
  testthat::expect_identical(hilos_para_comprimir(2L, 1L), 1L)
  testthat::expect_identical(hilos_para_comprimir(4L, 1L), 3L)
  testthat::expect_identical(hilos_para_comprimir(16L, 1L), 4L)
  # 8 n\u00facleos entre 2 im\u00e1genes son 4 para cada una, menos el que queda libre
  testthat::expect_identical(hilos_para_comprimir(8L, 2L), 3L)
  testthat::expect_identical(hilos_para_comprimir(8L, 8L), 1L)
  testthat::expect_identical(hilos_para_comprimir(4L, 8L), 1L)
})

testthat::test_that("cada tarea usa el reparto de su tanda y lo devuelve al terminar", {
  visto <- NULL
  testthat::local_mocked_bindings(hacer_tarea = function(tarea, plan) {
    visto <<- c(visto, .reparto_nucleos$a_la_vez)
    if (isTRUE(tarea$falla)) stop("falla de prueba")
    resultado_de_tarea("lista")
  })
  procesar_una_tarea(list(), list(a_la_vez = 3L))
  procesar_una_tarea(list(falla = TRUE), list(a_la_vez = 5L))
  procesar_una_tarea(list(), list())
  testthat::expect_identical(visto, c(3L, 5L, 1L))
  testthat::expect_identical(.reparto_nucleos$a_la_vez, 1L)
})
