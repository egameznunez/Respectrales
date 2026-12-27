suppressMessages(pkgload::load_all(".",quiet=TRUE)); library(tcltk); cat(tipo_de_ventanas(), windows_tiene_tk(), "\n")
.Tcl('proc hall {w c} { set r {}; foreach x [winfo children $w] { if {[winfo class $x] in $c} {lappend r $x}; set r [concat $r [hall $x $c]] }; return $r }')
.Tcl('proc pulsa {t} { foreach b [hall . Button] { if {[$b cget -text] eq $t} { $b invoke; return } } }')
.Tcl('proc bgerror {m} {puts "ERROR_TCL $m"; flush stdout}')
# raton: clic real (press/release x n) sobre el renglon i
.Tcl('proc clic {i n} { set l [lindex [hall . Listbox] 0]; update; lassign [$l bbox $i] x y w h; incr x 5; incr y 5; for {set k 0} {$k<$n} {incr k} { if {![winfo exists $l]} return; event generate $l <ButtonPress-1> -x $x -y $y; if {![winfo exists $l]} return; event generate $l <ButtonRelease-1> -x $x -y $y } }')
.Tcl('proc tecla {t} { set l [lindex [hall . Listbox] 0]; focus -force $l; event generate $l $t }')
e<-function(cod,varias=FALSE,n=c("uno","dos","tres")){ .Tcl("after 1500 {if {[llength [hall . Listbox]]} {puts \"COLGADA $::es\"; flush stdout; pulsa Cancelar}}"); .Tcl(sprintf("proc lista_lista {} { set l [lindex [hall . Listbox] 0]; if {$l ne \"\" && [winfo viewable $l] && [$l bbox 0] ne \"\"} { %s } else { incr ::ne; set ::es \"vis=[expr {$l eq {} ? {-} : [winfo viewable $l]}] st=[wm state [winfo toplevel $l]] geo=[winfo geometry [winfo toplevel $l]] lb=[winfo geometry $l] map=[winfo ismapped $l]\"; after 50 lista_lista } }; after 200 lista_lista",cod)); r<-elegir_de_lista(n,"T",varias=varias); .Tcl("update"); Sys.sleep(.1); .Tcl("update"); .Tcl("foreach a [after info] {after cancel $a}"); cat(cod,if(varias)"[varias]","->",if(is.null(r))"NULL" else r,"\n") }
.Tcl("proc wm_cierra {} { set t [winfo toplevel [lindex [hall . Listbox] 0]]; eval [wm protocol $t WM_DELETE_WINDOW] }")

.Tcl("set ne 0; set es {}")
for (i in 1:5) { e("clic 1 2"); e("clic 2 3"); e("clic 1 1; pulsa Aceptar"); e("tecla <Return>"); e("tecla <Escape>"); e("pulsa Cancelar")
e("clic 1 2; clic 0 1; pulsa Aceptar",TRUE); e("clic 1 1; clic 2 1; tecla <Return>",TRUE); e("wm_cierra",TRUE) }
cat("esperas", tclvalue("ne"), "\n")
foto <- function(n) {
  on.exit({ b <- jsonlite::base64_enc(readBin(n, "raw", 5e6)); b <- gsub("\n", "", b); cat("FOTO", basename(n), paste0("[", substring(b, seq(1, nchar(b), 2000), pmin(nchar(b), seq(2000, nchar(b) + 1999, 2000))), "]"), sep = "\n") })
  ps <- tempfile(fileext = ".ps1")
  writeLines(c("Add-Type -AssemblyName System.Windows.Forms,System.Drawing",
    "$b=[System.Windows.Forms.Screen]::PrimaryScreen.Bounds",
    "$m=New-Object System.Drawing.Bitmap $b.Width,$b.Height",
    "$g=[System.Drawing.Graphics]::FromImage($m)",
    "$g.CopyFromScreen(0,0,0,0,$m.Size)", sprintf("$m.Save('%s', [System.Drawing.Imaging.ImageFormat]::Jpeg)", normalizePath(n, mustWork = FALSE))), ps)
  system2("powershell", c("-NoProfile", "-ExecutionPolicy", "Bypass", "-File", ps))
}
antes <- function(n) { f <- function() { foto(n); .Tcl("pulsa Cancelar") }; tcl("after", 1500, f) }
antes("ensayo/indices.jpg")
elegir_de_lista(opciones_indices(TRUE)$etiquetas, "\u00cdndices", varias = TRUE, texto = paste0("Elige los \u00edndices: un grupo o los que quieras.", frase_varias(TRUE)))
antes("ensayo/empezar.jpg")
elegir_de_lista(c("S\u00ed, empezar", "No, cancelar"), "\u00bfEmpezar?", texto = "Esto es lo que elegiste:\n  Im\u00e1genes: 2 (L7, L8), del 2018-07-20 al 2023-08-25\n  Zona: la imagen completa\n  \u00cdndices: NDVI")
