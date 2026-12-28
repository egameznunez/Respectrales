# Arma la documentación completa en HTML y PDF a partir de manual.Rmd y de la
# ayuda de cada función (man/*.Rd). Necesita knitr, pandoc y Playwright (PDF).
# Uso, con el paquete ya instalado: Rscript documentacion/crear.R carpeta_de_salida
Sys.setenv(LC_ALL = "C.UTF-8")
aqui <- normalizePath("documentacion", mustWork = TRUE)
man <- normalizePath("man", mustWork = TRUE)
salida <- commandArgs(TRUE)[1]
dir.create(salida, recursive = TRUE, showWarnings = FALSE)
salida <- normalizePath(salida)
temas <- list(
  "Todo de una vez" = c("procesar_interactivo", "procesar_escenas", "procesar_multitemp"),
  "Preparar las imágenes y la zona" = c("buscar_escenas", "leer_poligono", "leer_escenas"),
  "Calcular y crear imágenes de color" = c("indices", "calcular_indices", "combinar_bandas"),
  "Revisar, guardar y citar" = c("diagnostico", "resultados", "citar_datos"))
titulos <- c(Description = "Descripción", Usage = "Uso", Arguments = "Argumentos", Details = "Detalles",
  Value = "Qué devuelve", `See Also` = "Ver también", References = "Referencias")

ficha <- function(f) {
  rd <- tempfile(fileext = ".Rd")
  x <- readLines(file.path(man, paste0(f, ".Rd")), encoding = "UTF-8")
  writeLines(gsub("\\\\doi\\{([^}]*)\\}", "\\\\href{https://doi.org/\\1}{doi:\\1}", x), rd)
  a <- tempfile(); suppressWarnings(tools::Rd2HTML(rd, a, package = "Respectrales", dynamic = FALSE))
  h <- paste(readLines(a, encoding = "UTF-8"), collapse = "\n")
  h <- sub("(<h3>Arguments</h3>\\s*)<table>", "\\1<table class=\"argumentos\">", h, perl = TRUE)
  h <- gsub("<table>", "<table class=\"ayuda\">", h, fixed = TRUE)
  h <- gsub("(?s)<tr>\\s*<td[^>]*>\\s*</td>\\s*</tr>", "", h, perl = TRUE)
  titulo <- sub("(?s).*?<h2[^>]*>(.*?)</h2>.*", "\\1", h, perl = TRUE)
  h <- sub("(?s).*?</h2>", "", h, perl = TRUE)
  h <- sub("(?s)<h3>Examples</h3>.*", "", h, perl = TRUE)
  h <- sub("(?s)<hr ?/?><div.*", "", h, perl = TRUE)
  for (i in names(titulos)) h <- sub(paste0("<h3>", i, "</h3>"), paste0("<h3>", titulos[[i]], "</h3>"), h, fixed = TRUE)
  h <- gsub("href=['\"][^'\"]*?(?:html/|help/)?([a-z_]+)\\.html['\"]", "href=\"#f-\\1\"", h, perl = TRUE)
  h <- gsub("<h3>", "<h4>", gsub("</h3>", "</h4>", h, fixed = TRUE), fixed = TRUE)
  # Ejemplos: lo que corre con las imágenes incluidas y, aparte, lo de \dontrun
  a <- tempfile(); tools::Rd2ex(rd, a)
  x <- readLines(a, encoding = "UTF-8")
  x <- x[(grep("^### \\*\\* Examples", x) + 1):length(x)]
  x <- x[!grepl("^## (Not run|End\\(Not run)", x)]
  no <- grepl("^##D", x)
  corre <- x[!no]
  while (length(corre) && !nzchar(corre[1])) corre <- corre[-1]
  while (length(corre) && !nzchar(corre[length(corre)])) corre <- corre[-length(corre)]
  propio <- sub("^##D ?", "", x[no])
  if (!length(corre) && identical(propio, paste0(f, "()"))) propio <- NULL
  c("", sprintf("## %s() {#f-%s .funcion}", f, f), "", sprintf("**%s**", titulo), "",
    "```{=html}", h, "```", "", if (length(corre) || length(propio)) c("#### Ejemplos", ""),
    if (length(corre)) c(sprintf("```{r ej-%s, fig.width=6.4, fig.height=3.7}", gsub("_", "-", f)), corre, "```", ""),
    if (length(propio)) c(if (length(corre)) "Para adaptar a tus imágenes:", "", "```r", propio, "```", ""))
}
fichas_de_ayuda <- function() {
  txt <- c("La misma ayuda aparece en R al escribir `?` y el nombre de la función, por ejemplo `?procesar_escenas`.", "",
    "| Tema | Funciones |", "|:---|:---|",
    vapply(names(temas), function(t) sprintf("| %s | %s |", t, paste(sprintf("[`%s()`](#f-%s)", temas[[t]], temas[[t]]), collapse = ", ")), ""),
    "", unlist(lapply(unlist(temas), ficha)))
  knitr::knit_child(text = txt, quiet = TRUE, envir = new.env(parent = globalenv()))
}
# Las figuras solo llevan pie cuando se escribió uno
knitr::render_markdown()
knitr::knit_hooks$set(plot = function(x, options) {
  pie <- if (is.null(options$fig.cap)) "" else options$fig.cap
  sprintf("\n![%s](%s)%s\n", pie, x, if (nzchar(pie)) "" else "{.mapa}")
})
trabajo <- file.path(salida, "trabajo"); dir.create(trabajo, showWarnings = FALSE)
antes <- setwd(trabajo)
knitr::knit(file.path(aqui, "manual.Rmd"), "manual.md", quiet = TRUE, encoding = "UTF-8")
file.copy(file.path(man, "figures", "logo.png"), "logo.png", overwrite = TRUE)
file.copy(file.path(aqui, "manual.css"), "manual.css", overwrite = TRUE)
v <- as.character(utils::packageVersion("Respectrales"))
portada <- c('<section class="portada"><img src="logo.png" alt="">', "<h1>Respectrales</h1>",
  "<p class='sub'>Índices espectrales y composiciones de color con Sentinel-2 y Landsat</p>",
  "<p class='tipo'>Documentación completa</p>",
  sprintf("<p class='datos'>Emmanuel Jesus Gamez Nuñez<br>Versión %s<br>%s</p></section>", v,
    paste(c("enero", "febrero", "marzo", "abril", "mayo", "junio", "julio", "agosto", "septiembre",
      "octubre", "noviembre", "diciembre")[as.integer(format(Sys.Date(), "%m"))], "de", format(Sys.Date(), "%Y"))))
writeLines(portada, "portada.html")
st <- system2("pandoc", c("manual.md", "-f", "markdown", "-t", "html5", "-s", "--toc", "--toc-depth=2",
  "--wrap=none", "--highlight-style=tango", "--embed-resources", "--css=manual.css", "-B", "portada.html",
  "-M", "pagetitle=Respectrales", "-M", "lang=es", "-V", "toc-title=Contenido", "-o", shQuote(file.path(salida, "Respectrales_documentacion.html"))))
setwd(antes)
stopifnot(st == 0)
