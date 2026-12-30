# Arma los dos documentos en PDF, con LaTeX: la documentación completa, a partir de
# manual.Rmd y de la ayuda de cada función (man/*.Rd), y la guía breve
# (guia_breve.tex). Necesita knitr, pandoc y pdflatex.
# Uso, con el paquete ya instalado: LC_ALL=C.UTF-8 Rscript documentacion/crear.R carpeta_de_salida
Sys.setenv(LC_ALL = "C.UTF-8")
# Sin UTF-8 desde el inicio, los acentos salen como <U+00E1>
if (!l10n_info()[["UTF-8"]]) stop("R no usa UTF-8. Ejecuta: LC_ALL=C.UTF-8 Rscript documentacion/crear.R carpeta_de_salida", call. = FALSE)
aqui <- normalizePath("documentacion", mustWork = TRUE)
man <- normalizePath("man", mustWork = TRUE)
salida <- commandArgs(TRUE)[1]
dir.create(salida, recursive = TRUE, showWarnings = FALSE)
salida <- normalizePath(salida)
temas <- list(
  "Procesamiento completo" = c("procesar_interactivo", "procesar_escenas", "procesar_multitemp"),
  "Imágenes y zona de estudio" = c("buscar_escenas", "leer_poligono", "leer_escenas"),
  "Índices y composiciones de color" = c("indices", "calcular_indices", "combinar_bandas"),
  "Revisión, archivos y citas" = c("diagnostico", "resultados", "citar_datos"))
crudo <- function(x) c("", "```{=latex}", x, "```", "")

# Tablas de la ayuda: ancho de cada columna según su texto y solo líneas horizontales
tabla_latex <- function(x) {
  filas <- strsplit(sub("\\s*\\\\\\\\\\{\\}\\s*$", "", x), "(?<!\\\\)&", perl = TRUE)
  # La letra de máquina de escribir ocupa más que la normal
  visible <- function(s) ifelse(grepl("texttt", s), 1.15, 1) * nchar(gsub("\\\\[A-Za-z]+\\{?|[{}\\\\]", "", gsub("\\\\LinkA\\{([^}]*)\\}\\{[^}]*\\}", "\\1", s)))
  largo <- apply(do.call(rbind, lapply(filas, visible)), 2, max)
  cabe <- 88
  col <- if (sum(largo) <= cabe) rep("l", length(largo)) else {
    ancho <- pmin(largo, cabe)
    corto <- largo <= 46
    ancho[!corto] <- (cabe - sum(largo[corto])) * largo[!corto] / sum(largo[!corto])
    sprintf(">{\\raggedright\\arraybackslash}p{%.3f\\linewidth}", 0.93 * ancho / sum(ancho))
  }
  filas <- vapply(filas, paste, "", collapse = " & ")
  c(sprintf("\\begin{longtable}{@{}%s@{}}", paste(col, collapse = "")), "\\toprule",
    paste(filas[1], "\\\\"), "\\midrule\\endhead", paste(filas[-1], "\\\\"), "\\bottomrule", "\\end{longtable}")
}

ficha <- function(f) {
  rd <- tempfile(fileext = ".Rd")
  x <- readLines(file.path(man, paste0(f, ".Rd")), encoding = "UTF-8")
  writeLines(gsub("\\\\doi\\{([^}]*)\\}", "\\\\url{https://doi.org/\\1}", x), rd)
  a <- tempfile()
  suppressWarnings(tools::Rd2latex(rd, a, outputEncoding = "UTF-8", writeEncoding = FALSE))
  h <- readLines(a, encoding = "UTF-8")
  h <- h[seq_len(grep("^\\\\begin\\{Examples\\}", h)[1] - 1)]
  h <- gsub("de -1 a 1", "de $-$1 a 1", h, fixed = TRUE)
  h <- gsub("\\\\AsIs\\{(\\\\texttt\\{[^{}]*\\})\\}", "\\1", h)
  while (length(i <- grep("^\\\\Tabular\\{", h))) {
    fin <- i[1] + which(h[-seq_len(i[1])] == "}")[1]
    h <- append(h[-(i[1]:fin)], tabla_latex(h[(i[1] + 1):(fin - 1)]), after = i[1] - 1)
  }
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
  c(crudo(h), crudo("\\begin{Examples}"),
    if (length(corre)) c(sprintf("```{r ej-%s, fig.width=6.4, fig.height=3.7}", gsub("_", "-", f)), corre, "```", ""),
    if (length(propio)) c("```r", propio, "```", ""),
    crudo("\\end{Examples}"))
}
fichas_de_ayuda <- function() {
  txt <- c("Esta parte reproduce las páginas de ayuda del paquete, que en R se consultan con un signo de interrogación y el nombre de la función, por ejemplo, `?procesar_escenas`. Cada página puede leerse por separado, por lo que repite algunas explicaciones de la Parte I.",
    crudo(c("\\begin{longtable}{@{}l>{\\raggedright\\arraybackslash}p{10.6cm}@{}}", "\\caption{Funciones del paquete, agrupadas por tema.}\\\\", "\\toprule Tema & Funciones \\\\ \\midrule",
      vapply(names(temas), function(t) sprintf("%s & %s \\\\", t, paste(sprintf("\\hyperlink{Rfn.%s}{\\texttt{%s()}}",
        gsub("_", ".Rul.", temas[[t]]), gsub("_", "\\\\_", temas[[t]])), collapse = ", ")), ""),
      "\\bottomrule", "\\end{longtable}")), unlist(lapply(unlist(temas), ficha)))
  knitr::knit_child(text = txt, quiet = TRUE, envir = new.env(parent = globalenv()))
}
knitr::render_markdown()
# Los renglones muy largos de la consola se parten para que quepan en la hoja
salida_md <- knitr::knit_hooks$get("output")
knitr::knit_hooks$set(output = function(x, options) {
  x <- strsplit(x, "\n", fixed = TRUE)[[1]]
  largo <- nchar(x) > 95
  x[largo] <- vapply(x[largo], function(s) {
    s <- sub("^## ?", "", s)
    sangria <- nchar(sub("^( *).*", "\\1", s))
    paste(paste0("## ", strwrap(s, 91, indent = sangria, exdent = sangria + 2)), collapse = "\n")
  }, "")
  salida_md(paste0(paste(x, collapse = "\n"), "\n"), options)
})
knitr::knit_hooks$set(plot = function(x, options) {
  img <- sprintf("\\includegraphics[width=%.2f\\linewidth]{%s}", if (options$fig.width > 7) min(1, 4 / options$fig.height) else 0.72, x)
  paste(crudo(if (is.null(options$fig.cap)) c("\\begin{center}", img, "\\end{center}") else
    c("\\begin{figure}[H]", "\\centering", img, sprintf("\\caption{%s\\label{fig:%s}}", options$fig.cap, options$label), "\\end{figure}")),
    collapse = "\n")
})
trabajo <- file.path(salida, "trabajo"); dir.create(trabajo, showWarnings = FALSE)
file.copy(file.path(man, "figures", "logo.png"), trabajo, overwrite = TRUE)
antes <- setwd(trabajo)
knitr::knit(file.path(aqui, "manual.Rmd"), "manual.md", quiet = TRUE, encoding = "UTF-8")
d <- utils::packageDescription("Respectrales")
meses <- c("enero", "febrero", "marzo", "abril", "mayo", "junio", "julio", "agosto", "septiembre", "octubre", "noviembre", "diciembre")
hoy <- Sys.Date()
fecha <- sprintf("%d de %s de %s", as.integer(format(hoy, "%d")), meses[as.integer(format(hoy, "%m"))], format(hoy, "%Y"))
dato <- c(Paquete = "Respectrales", Licencia = gsub(">=", "$\\\\geq$", d$License), `Requiere` = gsub(">=", "$\\\\geq$", paste0(d$Depends, ", ", grep("^terra", trimws(strsplit(d$Imports, ",")[[1]]), value = TRUE))),
  Sistemas = "Windows y Linux", Repositorio = "\\url{https://github.com/egameznunez/Respectrales}",
  DOI = "\\url{https://doi.org/10.5281/zenodo.25734877}")
writeLines(paste(names(dato), "&", dato, "\\\\"), "ficha.tex")
st <- system2("pandoc", c("manual.md", "-f", "markdown", "-t", "latex", "--wrap=none", "--no-highlight",
  "--top-level-division=section", paste0("--template=", shQuote(file.path(aqui, "plantilla.tex"))),
  "-V", paste0("version=", d$Version), "-V", shQuote(paste0("fecha=", fecha)),
  "-V", shQuote(paste0("ficha=", paste(readLines("ficha.tex"), collapse = " "))), "-o", "Respectrales_documentacion.tex"))
stopifnot(st == 0)
# Las tablas pasan completas a la página siguiente si no caben, en lugar de cortarse
tex <- paste(readLines("Respectrales_documentacion.tex", encoding = "UTF-8"), collapse = "\n")
lugar <- gregexpr("(?s)\\\\begin\\{longtable\\}.*?\\\\end\\{longtable\\}", tex, perl = TRUE)
regmatches(tex, lugar) <- lapply(regmatches(tex, lugar), function(t) vapply(t, function(x) {
  titulo <- regmatches(x, regexpr("\\\\caption\\{.*?\\}(\\\\tabularnewline|\\\\\\\\)(?=\n|$)", x, perl = TRUE))
  x <- sub("(?s)\\\\endfirsthead.*?\\\\endlastfoot", "", x, perl = TRUE)
  if (length(titulo)) x <- sub(titulo, "", x, fixed = TRUE)
  x <- gsub("\\endhead", "", x, fixed = TRUE)
  x <- sub("\\begin{longtable}[]", "\\begin{longtable}", x, fixed = TRUE)
  x <- gsub("{longtable}", "{tabular}", x, fixed = TRUE)
  x <- sub("(\\\\bottomrule(\\\\noalign\\{\\})?\\s*)?\\\\end\\{tabular\\}", "\\\\bottomrule\n\\\\end{tabular}", x)
  if (!length(titulo)) return(paste0("\\begin{center}\\small\n", x, "\n\\end{center}"))
  paste0("\\begin{table}[H]\\centering\\small\n", sub("(\\\\tabularnewline|\\\\\\\\)$", "", titulo), "\n", x, "\n\\end{table}")
}, "", USE.NAMES = FALSE))
writeLines(tex, "Respectrales_documentacion.tex", useBytes = TRUE)
guia <- readLines(file.path(aqui, "guia_breve.tex"), encoding = "UTF-8")
guia <- gsub("@fecha@", fecha, gsub("@version@", d$Version, guia, fixed = TRUE), fixed = TRUE)
writeLines(guia, "Guia_breve_Respectrales.tex", useBytes = TRUE)
documentos <- c("Respectrales_documentacion", "Guia_breve_Respectrales")
for (doc in documentos) {
  registro <- paste0(doc, "_latex.txt")
  for (i in 1:3) st <- system2("pdflatex", c("-interaction=nonstopmode", "-halt-on-error", paste0(doc, ".tex")), stdout = registro)
  if (st != 0) stop("LaTeX no pudo armar el PDF. Revisa ", file.path(trabajo, registro), call. = FALSE)
}
setwd(antes)
file.copy(file.path(trabajo, paste0(documentos, ".pdf")), salida, overwrite = TRUE)
