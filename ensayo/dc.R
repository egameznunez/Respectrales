suppressMessages(pkgload::load_all(".",quiet=TRUE)); library(tcltk); cat(tipo_de_ventanas(), windows_tiene_tk(), "\n")
.Tcl('proc hall {w c} { set r {}; foreach x [winfo children $w] { if {[winfo class $x] in $c} {lappend r $x}; set r [concat $r [hall $x $c]] }; return $r }')
.Tcl('proc pulsa {t} { foreach b [hall . Button] { if {[$b cget -text] eq $t} { $b invoke; return } } }')
.Tcl('proc bgerror {m} {puts "ERROR_TCL $m"; flush stdout}')
# raton: clic real (press/release x n) sobre el renglon i
.Tcl('proc clic {i n} { set l [lindex [hall . Listbox] 0]; update; lassign [$l bbox $i] x y w h; incr x 5; incr y 5; for {set k 0} {$k<$n} {incr k} { if {![winfo exists $l]} return; event generate $l <ButtonPress-1> -x $x -y $y; if {![winfo exists $l]} return; event generate $l <ButtonRelease-1> -x $x -y $y } }')
.Tcl('proc tecla {t} { set l [lindex [hall . Listbox] 0]; focus -force $l; event generate $l $t }')
e<-function(cod,varias=FALSE,n=c("uno","dos","tres")){ .Tcl("after 1500 {if {[llength [hall . Listbox]]} {puts \"COLGADA $::es\"; flush stdout; pulsa Cancelar}}"); .Tcl(sprintf("proc lista_lista {} { set l [lindex [hall . Listbox] 0]; if {$l ne \"\" && [winfo viewable $l] && [$l bbox 0] ne \"\"} { %s } else { incr ::ne; set ::es \"vis=[expr {$l eq {} ? {-} : [winfo viewable $l]}] st=[wm state [winfo toplevel $l]] geo=[winfo geometry [winfo toplevel $l]] lb=[winfo geometry $l] map=[winfo ismapped $l]\"; after 50 lista_lista } }; after 200 lista_lista",cod)); r<-elegir_de_lista(n,"T",varias=varias); .Tcl("update"); Sys.sleep(.1); .Tcl("update"); .Tcl("foreach a [after info] {after cancel $a}"); cat(cod,if(varias)"[varias]","->",if(is.null(r))"NULL" else r,"\n") }
.Tcl("proc wm_cierra {} { set t [winfo toplevel [lindex [hall . Listbox] 0]]; eval [wm protocol $t WM_DELETE_WINDOW] }")

ns <- asNamespace("Respectrales"); orig <- deparse(ventana_lista_tk, width.cutoff = 500L)
pon <- function(txt) { f <- eval(parse(text = txt), ns); environment(f) <- ns; unlockBinding("ventana_lista_tk", ns); assign("ventana_lista_tk", f, ns) }
quita <- function(txt, pat) { k <- grep(pat, txt); stopifnot(length(k) > 0); txt[-k] }

tras <- function(txt, pat, nueva) { k <- grep(pat, txt)[1L]; stopifnot(!is.na(k)); append(txt, nueva, k) }
antes_de <- function(txt, pat, nueva) { k <- grep(pat, txt)[1L]; stopifnot(!is.na(k)); append(txt, nueva, k - 1L) }
servicio <- function(txt) antes_de(tras(txt, "^\\{$", c("modo <- tcltk::tclServiceMode(FALSE)", "on.exit(tcltk::tclServiceMode(modo), add = TRUE)")), "deiconify", "tcltk::tclServiceMode(modo)")
V <- list(original = orig,
  servicio = servicio(orig),
  servicio_sin_withdraw = quita(servicio(orig), "withdraw"),
  idle = antes_de(orig, "deiconify", 'tcltk::tcl("update", "idletasks")'))
.Tcl("set ne 0; set es {}")
for (v in names(V)) { cat("=== ", v, "\n"); pon(V[[v]]); .Tcl("set ne 0"); for (i in seq_len(if (.Platform$OS.type == "windows") 30 else 4)) e("clic 1 2"); cat("esperas", tclvalue("ne"), "\n") }
