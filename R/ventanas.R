#' Indicar si hay una persona interactuando con R
#'
#' Envoltorio interno de [base::interactive()] para poder simular la sesión en
#' las pruebas.
#'
#' @return Valor lógico: `TRUE` si la sesión es interactiva.
#' @noRd
hay_persona <- function() {
  interactive()
}

#' Leer una línea escrita por la persona en la consola
#'
#' Envoltorio interno de [base::readline()] para poder simular respuestas en
#' las pruebas.
#'
#' @param texto Texto que se muestra antes de esperar la respuesta.
#'
#' @return Cadena de texto introducida por la persona.
#' @noRd
leer_linea <- function(texto) {
  readline(texto)
}

#' Detectar qué tipo de ventanas está disponible
#'
#' Determina si las preguntas se abrirán con ventanas nativas de Windows,
#' ventanas de Tcl/Tk o mediante la consola.
#'
#' @return Una cadena: `"windows"`, `"tk"` o `"consola"`.
#' @noRd
tipo_de_ventanas <- function() {
  if (identical(.Platform$OS.type, "windows")) {
    return("windows")
  }

  if (!nzchar(Sys.getenv("DISPLAY", unset = ""))) {
    return("consola")
  }

  if (!isTRUE(unname(capabilities("tcltk")))) {
    return("consola")
  }

  tk_listo <- tryCatch(
    isTRUE(suppressWarnings(requireNamespace("tcltk", quietly = TRUE))) &&
      isTRUE(suppressWarnings(tcltk::.TkUp)),
    error = function(e) FALSE
  )

  if (tk_listo) {
    return("tk")
  }

  "consola"
}

#' Saber si en Windows se puede usar la ventana propia de listas
#'
#' R para Windows incluye Tcl/Tk. Si por alguna razón no está, se usa la lista
#' del sistema, que no admite explicaciones.
#'
#' @return Valor lógico.
#' @noRd
windows_tiene_tk <- function() {
  tryCatch(
    isTRUE(unname(capabilities("tcltk"))) &&
      isTRUE(suppressWarnings(requireNamespace("tcltk", quietly = TRUE))),
    error = function(e) FALSE
  )
}

#' Abrir ventana del sistema para elegir una carpeta
#'
#' @param tipo Tipo de ventana (`"windows"` o `"tk"`).
#' @param titulo Título de la ventana.
#'
#' @return Resultado crudo de la ventana.
#' @noRd
llamar_ventana_carpeta <- function(tipo, titulo) {
  if (identical(tipo, "windows")) {
    getExportedValue("utils", "choose.dir")(caption = titulo)
  } else {
    tcltk::tk_choose.dir(caption = titulo)
  }
}

#' Abrir ventana del sistema para elegir un archivo de polígono
#'
#' @param tipo Tipo de ventana (`"windows"` o `"tk"`).
#' @param titulo Título de la ventana.
#'
#' @return Resultado crudo de la ventana.
#' @noRd
llamar_ventana_archivo_poligono <- function(tipo, titulo) {
  if (identical(tipo, "windows")) {
    filtros <- matrix(
      c(
        "Pol\u00edgonos (*.shp, *.kml, *.kmz, *.gpkg)",
        "*.shp;*.kml;*.kmz;*.gpkg"
      ),
      nrow = 1L,
      ncol = 2L
    )
    getExportedValue("utils", "choose.files")(
      caption = titulo,
      multi = FALSE,
      filters = filtros,
      index = 1L
    )
  } else {
    filtros <- matrix(
      c(
        "Pol\u00edgonos",
        ".shp .kml .kmz .gpkg .SHP .KML .KMZ .GPKG"
      ),
      nrow = 1L,
      ncol = 2L
    )
    tcltk::tk_choose.files(
      caption = titulo,
      multi = FALSE,
      filters = filtros
    )
  }
}

#' Tamaño de letra para la ventana de listas de Tcl/Tk
#'
#' La letra crece con la altura de la pantalla, para que se lea en pantallas de
#' mucha resolución, y nunca es menor que la del sistema.
#'
#' @param alto_pantalla Altura de la pantalla, en píxeles.
#' @param letra_sistema Tamaño de la letra del sistema, en píxeles.
#'
#' @return Entero con el tamaño de letra, en píxeles.
#' @noRd
tamano_letra_lista <- function(alto_pantalla, letra_sistema) {
  as.integer(max(letra_sistema, min(round(alto_pantalla / 54), 40)))
}

#' Medidas de la lista en la ventana de Tcl/Tk
#'
#' @param ancho_texto Ancho de la opción más larga, en píxeles.
#' @param ancho_letra Ancho de un carácter, en píxeles.
#' @param alto_renglon Alto de un renglón, en píxeles.
#' @param n Número de opciones.
#' @param ancho_pantalla,alto_pantalla Medidas de la pantalla, en píxeles.
#'
#' @return Lista con `ancho` (en caracteres) y `renglones`.
#' @noRd
medidas_lista <- function(ancho_texto, ancho_letra, alto_renglon, n,
                          ancho_pantalla, alto_pantalla) {
  ancho_maximo <- floor(0.8 * ancho_pantalla / ancho_letra)
  renglones_maximo <- max(3, floor(0.5 * alto_pantalla / alto_renglon))
  list(
    ancho = as.integer(min(max(ceiling(ancho_texto / ancho_letra) + 2, 60), ancho_maximo)),
    renglones = as.integer(min(max(n, 3), renglones_maximo))
  )
}

#' Ventana propia de Tcl/Tk para elegir de una lista
#'
#' Sustituye a `tcltk::tk_select.list()`, que se encoge al ancho del texto y
#' cancela si se acepta sin haber elegido. Aquí, aceptar sin elegir muestra un
#' aviso y la ventana sigue abierta.
#'
#' @inheritParams llamar_ventana_lista
#'
#' @return Texto de las opciones elegidas, o `character(0)` si se cancela.
#' @noRd
ventana_lista_tk <- function(opciones, titulo, varias = FALSE, texto = NULL) {
  numero <- function(...) as.numeric(tcltk::tclvalue(tcltk::tcl(...)))
  if (is.null(texto)) {
    texto <- if (varias) {
      "Haz clic en cada opci\u00f3n que quieras; otro clic la quita."
    } else {
      "Elige una opci\u00f3n y pulsa Aceptar."
    }
  }

  # Tk no dibuja nada hasta que la ventana está completa. Sin esto, en Windows
  # la lista a veces salía aplastada, sin renglones a la vista.
  modo <- tcltk::tclServiceMode(FALSE)
  on.exit(tcltk::tclServiceMode(modo), add = TRUE)

  ventana <- tcltk::tktoplevel()
  on.exit(try(tcltk::tkdestroy(ventana), silent = TRUE), add = TRUE)
  tcltk::tkwm.withdraw(ventana)
  tcltk::tkwm.title(ventana, titulo)

  ancho_pantalla <- numero("winfo", "screenwidth", ventana)
  alto_pantalla <- numero("winfo", "screenheight", ventana)
  familia <- tcltk::tclvalue(
    tcltk::tcl("font", "actual", "TkDefaultFont", "-family")
  )
  # `ascent` aproxima el tamaño de la letra del sistema en píxeles.
  px <- tamano_letra_lista(
    alto_pantalla,
    numero("font", "metrics", "TkDefaultFont", "-ascent")
  )
  letra <- tcltk::tkfont.create(family = familia, size = -px)
  negrita <- tcltk::tkfont.create(family = familia, size = -px, weight = "bold")
  on.exit({
    try(tcltk::tkfont.delete(letra), silent = TRUE)
    try(tcltk::tkfont.delete(negrita), silent = TRUE)
  }, add = TRUE)

  ancho_letra <- numero("font", "measure", letra, "0")
  medidas <- medidas_lista(
    ancho_texto = max(vapply(
      opciones,
      function(x) numero("font", "measure", letra, x),
      numeric(1)
    )),
    ancho_letra = ancho_letra,
    alto_renglon = numero("font", "metrics", letra, "-linespace"),
    n = length(opciones),
    ancho_pantalla = ancho_pantalla,
    alto_pantalla = alto_pantalla
  )
  margen <- px

  etiqueta <- function(contenido, ...) {
    tcltk::tklabel(
      ventana,
      text = contenido,
      justify = "left",
      anchor = "w",
      wraplength = as.integer(medidas$ancho * ancho_letra),
      ...
    )
  }
  tcltk::tkpack(
    etiqueta(titulo, font = negrita),
    side = "top", fill = "x", padx = margen, pady = c(margen, 0)
  )
  tcltk::tkpack(
    etiqueta(texto, font = letra),
    side = "top", fill = "x", padx = margen, pady = margen %/% 2L
  )

  elegidas <- character()
  aviso <- etiqueta("", font = letra, fg = "#b00020")

  aceptar <- function() {
    if (!identical(tcltk::tclvalue(tcltk::tkwinfo("exists", ventana)), "1")) {
      return(invisible(NULL))
    }
    posiciones <- suppressWarnings(as.integer(
      strsplit(tcltk::tclvalue(tcltk::tkcurselection(lista)), " +")[[1L]]
    ))
    posiciones <- posiciones[!is.na(posiciones)]
    if (length(posiciones) == 0L) {
      tcltk::tkconfigure(
        aviso,
        text = "Primero haz clic en una opci\u00f3n, o pulsa Cancelar."
      )
      return(invisible(NULL))
    }
    elegidas <<- opciones[posiciones + 1L]
    tcltk::tkdestroy(ventana)
  }
  cancelar <- function() tcltk::tkdestroy(ventana)

  # Los botones se colocan antes que la lista para que nunca queden fuera.
  botones <- tcltk::tkframe(ventana)
  boton <- function(texto_boton, accion) {
    tcltk::tkbutton(
      botones, text = texto_boton, command = accion, font = letra, width = 10
    )
  }
  tcltk::tkpack(
    boton("Aceptar", aceptar), boton("Cancelar", cancelar),
    side = "left", padx = margen %/% 2L
  )
  tcltk::tkpack(botones, side = "bottom", pady = c(margen %/% 2L, margen))
  tcltk::tkpack(aviso, side = "bottom", fill = "x", padx = margen)

  marco <- tcltk::tkframe(ventana)
  tcltk::tkpack(
    marco,
    side = "top", fill = "both", expand = TRUE, padx = margen
  )
  barra <- tcltk::tkscrollbar(
    marco,
    command = function(...) tcltk::tkyview(lista, ...)
  )
  # `exportselection = FALSE`: copiar texto en otro programa no borra lo elegido.
  lista <- tcltk::tklistbox(
    marco,
    width = medidas$ancho,
    height = medidas$renglones,
    font = letra,
    selectmode = if (varias) "multiple" else "browse",
    activestyle = if (varias) "dotbox" else "none",
    exportselection = FALSE,
    background = "white",
    foreground = "black",
    selectbackground = "#1f6fb2",
    selectforeground = "white",
    yscrollcommand = function(...) tcltk::tkset(barra, ...)
  )
  for (opcion in opciones) {
    tcltk::tkinsert(lista, "end", opcion)
  }
  if (length(opciones) > medidas$renglones) {
    tcltk::tkpack(barra, side = "right", fill = "y")
  }
  tcltk::tkpack(lista, side = "left", fill = "both", expand = TRUE)

  if (!varias) {
    tcltk::tkselection.set(lista, 0)
    # Se espera a que Tk termine de atender el clic: si la ventana se cierra
    # antes, Tk busca una lista que ya no existe y muestra un error.
    tcltk::tkbind(
      lista,
      "<Double-ButtonRelease-1>",
      function() tcltk::tcl("after", "idle", aceptar)
    )
  }
  tcltk::tkbind(ventana, "<Return>", aceptar)
  tcltk::tkbind(ventana, "<Escape>", cancelar)
  tcltk::tkwm.protocol(ventana, "WM_DELETE_WINDOW", cancelar)

  tcltk::tcl("update", "idletasks")
  tcltk::tclServiceMode(modo)
  tcltk::tkwm.deiconify(ventana)
  # Se pone un momento encima de todo para que no quede detrás de R.
  try(tcltk::tcl("wm", "attributes", ventana, "-topmost", 1), silent = TRUE)
  tcltk::tkraise(ventana)
  tcltk::tcl("update")
  try(tcltk::tcl("wm", "attributes", ventana, "-topmost", 0), silent = TRUE)
  tcltk::tkfocus("-force", lista)
  tcltk::tkwait.window(ventana)

  elegidas
}

#' Abrir ventana del sistema para elegir opciones de una lista
#'
#' @param tipo Tipo de ventana (`"windows"` o `"tk"`).
#' @param opciones Vector de texto con las opciones a mostrar.
#' @param titulo Título de la ventana.
#' @param varias Valor lógico; si es `TRUE`, permite elegir varias opciones.
#' @param texto Explicación que se muestra dentro de la ventana de Tcl/Tk. La
#'   lista del sistema de Windows, que solo se usa si Tcl/Tk falla, no admite
#'   texto; ahí se lee en la consola.
#'
#' @return Resultado crudo de la ventana.
#' @noRd
llamar_ventana_lista <- function(tipo, opciones, titulo, varias = FALSE,
                                 texto = NULL) {
  if (!identical(tipo, "windows")) {
    return(
      ventana_lista_tk(opciones, titulo, varias = isTRUE(varias), texto = texto)
    )
  }

  if (windows_tiene_tk()) {
    propia <- tryCatch(
      list(
        valor = ventana_lista_tk(
          opciones, titulo,
          varias = isTRUE(varias), texto = texto
        )
      ),
      error = function(e) NULL
    )
    if (!is.null(propia)) {
      return(propia$valor)
    }
  }

  utils::select.list(
    opciones,
    preselect = if (isTRUE(varias)) NULL else opciones[[1L]],
    multiple = isTRUE(varias),
    title = if (isTRUE(varias)) {
      paste0(titulo, " (Ctrl + clic para elegir varias)")
    } else {
      titulo
    },
    graphics = TRUE
  )
}

#' Normalizar una ruta devuelta por una ventana
#'
#' Convierte cancelaciones (`NULL`, vector vacío, `NA` o `""`) en `NULL`, y las
#' rutas válidas a diagonales normales con [base::normalizePath()].
#'
#' @param ruta Resultado devuelto por la ventana.
#'
#' @return Ruta normalizada o `NULL`.
#' @noRd
normalizar_ruta_ventana <- function(ruta) {
  if (is.null(ruta) || length(ruta) == 0L) {
    return(NULL)
  }
  valor <- as.character(ruta[[1L]])
  if (is.na(valor) || !nzchar(valor)) {
    return(NULL)
  }
  normalizePath(valor, winslash = "/", mustWork = FALSE)
}

#' Limpiar una ruta escrita en la consola
#'
#' Quita espacios y comillas simples o dobles de los extremos.
#'
#' @param entrada Cadena escrita por la persona.
#'
#' @return Cadena limpia (vacía si se cancela).
#' @noRd
limpiar_ruta_consola <- function(entrada) {
  if (is.null(entrada) || length(entrada) == 0L || is.na(entrada[[1L]])) {
    return("")
  }
  texto <- trimws(as.character(entrada[[1L]]))
  while (nzchar(texto) && grepl("^[\"']|[\"']$", texto)) {
    texto <- sub("^[\"']+", "", texto)
    texto <- sub("[\"']+$", "", texto)
    texto <- trimws(texto)
  }
  texto
}

#' Pedir una ruta de carpeta o archivo en la consola
#'
#' @param titulo Título explicativo del elemento que se solicita.
#' @param tipo `"carpeta"` o `"archivo"`.
#'
#' @return Ruta normalizada o `NULL` si se deja vacío para cancelar.
#' @noRd
elegir_ruta_consola <- function(titulo, tipo = c("carpeta", "archivo")) {
  tipo <- match.arg(tipo)
  titulo_limpio <- sub("\\.$", "", titulo)
  informar(
    titulo_limpio,
    ". Escribe la ruta completa, o deja vac\u00edo para cancelar."
  )

  repeat {
    entrada <- leer_linea("Ruta: ")
    texto <- limpiar_ruta_consola(entrada)

    if (!nzchar(texto)) {
      return(NULL)
    }

    ruta <- path.expand(texto)
    existe <- if (identical(tipo, "carpeta")) {
      dir.exists(ruta)
    } else {
      file.exists(ruta) && !dir.exists(ruta)
    }

    if (existe) {
      return(normalizePath(ruta, winslash = "/", mustWork = FALSE))
    }

    if (identical(tipo, "carpeta")) {
      informar("No encontr\u00e9 esa carpeta. Revisa la ruta.")
    } else {
      informar("No encontr\u00e9 ese archivo. Revisa la ruta.")
    }
  }
}

#' Convertir la selección devuelta por una ventana de lista a posiciones enteras
#'
#' @param seleccion Vector de texto devuelto por la ventana.
#' @param opciones Vector original de opciones.
#'
#' @return Vector de enteros en orden ascendente, o `NULL` si se canceló.
#' @noRd
posiciones_de_seleccion <- function(seleccion, opciones) {
  if (is.null(seleccion) || length(seleccion) == 0L) {
    return(NULL)
  }
  seleccion <- as.character(seleccion)
  seleccion <- seleccion[!is.na(seleccion)]
  if (length(seleccion) == 0L) {
    return(NULL)
  }
  if (length(seleccion) == 1L && !nzchar(seleccion) && !("" %in% opciones)) {
    return(NULL)
  }
  pos <- match(seleccion, opciones)
  pos <- pos[!is.na(pos)]
  if (length(pos) == 0L) {
    return(NULL)
  }
  sort(unique(as.integer(pos)))
}

#' Pedir una o varias opciones de una lista en la consola
#'
#' @param opciones Vector de texto con las opciones.
#' @param titulo Título de la pregunta.
#' @param varias Valor lógico; `TRUE` permite varias opciones.
#'
#' @return Vector de enteros en orden ascendente, o `NULL` si se cancela.
#' @noRd
elegir_de_lista_consola <- function(opciones, titulo, varias = FALSE) {
  n <- length(opciones)
  if (n == 0L) {
    return(NULL)
  }

  lineas <- c(titulo, paste0("  ", seq_len(n), ". ", opciones))
  informar(paste(lineas, collapse = "\n"))

  pregunta <- if (isTRUE(varias)) {
    "N\u00fameros, por ejemplo 1, 3 (0 para cancelar): "
  } else {
    "N\u00famero (0 para cancelar): "
  }

  repeat {
    entrada <- leer_linea(pregunta)
    if (is.null(entrada) || length(entrada) == 0L || is.na(entrada[[1L]])) {
      return(NULL)
    }

    texto <- trimws(as.character(entrada[[1L]]))
    if (!nzchar(texto)) {
      return(NULL)
    }

    partes <- strsplit(texto, "[,;[:space:]]+")[[1L]]
    partes <- partes[nzchar(partes)]

    if (length(partes) == 0L || !all(grepl("^[0-9]+$", partes))) {
      informar(
        "No entend\u00ed \"", texto,
        "\". Escribe solo n\u00fameros de la lista."
      )
      next
    }

    nums <- suppressWarnings(as.integer(partes))
    if (anyNA(nums)) {
      informar(
        "No entend\u00ed \"", texto,
        "\". Escribe solo n\u00fameros de la lista."
      )
      next
    }

    if (length(nums) == 1L && nums == 0L) {
      return(NULL)
    }

    if (any(nums < 1L | nums > n) || (!isTRUE(varias) && length(nums) > 1L)) {
      informar(
        "No entend\u00ed \"", texto,
        "\". Escribe solo n\u00fameros de la lista."
      )
      next
    }

    return(sort(unique(nums)))
  }
}

#' Pedir a la persona que elija una carpeta
#'
#' Abre una ventana nativa de Windows o de Tcl/Tk según disponibilidad; si no
#' hay ventanas o falla al abrir, pide la ruta en la consola.
#'
#' @param titulo Título de la ventana o indicación en la consola.
#'
#' @return Ruta normalizada con diagonales normales, o `NULL` si se cancela.
#' @noRd
elegir_carpeta <- function(titulo) {
  tipo <- tipo_de_ventanas()

  if (identical(tipo, "consola")) {
    return(elegir_ruta_consola(titulo, tipo = "carpeta"))
  }

  res <- tryCatch(
    list(ok = TRUE, valor = llamar_ventana_carpeta(tipo, titulo)),
    error = function(e) list(ok = FALSE, valor = NULL)
  )

  if (!res$ok) {
    informar("No se pudo abrir la ventana. Responde aqu\u00ed, en la consola.")
    return(elegir_ruta_consola(titulo, tipo = "carpeta"))
  }

  normalizar_ruta_ventana(res$valor)
}

#' Pedir a la persona que elija un archivo de polígono
#'
#' Abre una ventana nativa de Windows o de Tcl/Tk filtrada para archivos
#' `.shp`, `.kml`, `.kmz` y `.gpkg`; si no hay ventanas o falla al abrir, pide
#' la ruta en la consola.
#'
#' @param titulo Título de la ventana o indicación en la consola.
#'
#' @return Ruta normalizada con diagonales normales, o `NULL` si se cancela.
#' @noRd
elegir_archivo_poligono <- function(titulo) {
  tipo <- tipo_de_ventanas()

  if (identical(tipo, "consola")) {
    return(elegir_ruta_consola(titulo, tipo = "archivo"))
  }

  res <- tryCatch(
    list(ok = TRUE, valor = llamar_ventana_archivo_poligono(tipo, titulo)),
    error = function(e) list(ok = FALSE, valor = NULL)
  )

  if (!res$ok) {
    informar("No se pudo abrir la ventana. Responde aqu\u00ed, en la consola.")
    return(elegir_ruta_consola(titulo, tipo = "archivo"))
  }

  normalizar_ruta_ventana(res$valor)
}

#' Pedir a la persona que elija una o varias opciones de una lista
#'
#' Abre una ventana nativa de Windows o de Tcl/Tk; si no hay ventanas o falla
#' al abrir, muestra la lista numerada en la consola.
#'
#' @param opciones Vector de texto con las opciones.
#' @param titulo Título de la ventana o encabezado en la consola.
#' @param varias Valor lógico; si es `TRUE`, permite elegir varias opciones.
#' @param texto Explicación que se muestra dentro de la ventana, o `NULL`.
#'
#' @return Vector de enteros con las posiciones elegidas en orden ascendente, o
#'   `NULL` si se cancela o no se elige nada.
#' @noRd
elegir_de_lista <- function(opciones, titulo, varias = FALSE, texto = NULL) {
  if (length(opciones) == 0L) {
    return(NULL)
  }

  tipo <- tipo_de_ventanas()

  if (identical(tipo, "consola")) {
    return(elegir_de_lista_consola(opciones, titulo, varias = varias))
  }

  res <- tryCatch(
    list(
      ok = TRUE,
      valor = llamar_ventana_lista(
        tipo, opciones, titulo,
        varias = varias, texto = texto
      )
    ),
    error = function(e) list(ok = FALSE, valor = NULL)
  )

  if (!res$ok) {
    informar("No se pudo abrir la ventana. Responde aqu\u00ed, en la consola.")
    return(elegir_de_lista_consola(opciones, titulo, varias = varias))
  }

  posiciones_de_seleccion(res$valor, opciones)
}
