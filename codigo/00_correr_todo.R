# 00_correr_todo.R — Reproduce el proyecto completo, de los datos crudos al PDF del informe.
# Correr desde la raíz del repositorio:   Rscript codigo/00_correr_todo.R
#
# Al empezar guarda una copia de las cifras y los resultados que vienen en el repositorio; al terminar compara
# cada cifra del informe (texto exacto) y cada resultado numérico (tolerancia 1e-8) contra esa copia.
if (!file.exists("codigo/comun.R")) stop("Corre este script desde la raíz del repositorio.")
t0 <- Sys.time()
ref <- tempfile("referencia_"); dir.create(ref)
if (file.exists("informe/cifras.tex")) file.copy("informe/cifras.tex", ref)
if (dir.exists("resultados")) file.copy("resultados", ref, recursive = TRUE)

corre <- function(script) {
  cat("\n==========", script, "\n")
  st <- system2(file.path(R.home("bin"), "Rscript"), script)
  if (st != 0) stop("Falló ", script, ". Se detiene la corrida.")
}
pasos <- c("codigo/01_descarga_datos.R",
           "codigo/replicacion/10_tabla2_did.R", "codigo/replicacion/11_figura5_event_study.R", "codigo/replicacion/12_placebo_gas.R",
           "codigo/extension/20_tratamiento.R", "codigo/extension/21_homicidios_inegi.R", "codigo/extension/22_panel.R",
           "codigo/extension/23_did_event_study.R", "codigo/extension/24_event_study_no_vecinos.R",
           "codigo/extension/25_progresivas_descriptivos.R", "codigo/extension/26_desbordamiento.R",
           "codigo/extension/27_desbordamiento_tercil.R", "codigo/informe/30_cifras_tablas_figuras.R")
for (p in pasos) corre(p)

# Compilación del informe (requiere una distribución de LaTeX con pdflatex)
if (nzchar(Sys.which("pdflatex"))) {
  owd <- setwd("informe")
  for (i in 1:2) system2("pdflatex", c("-interaction=nonstopmode", "informe.tex"), stdout = FALSE)
  setwd(owd); cat("\nPDF: informe/informe.pdf\n")
} else cat("\nNo se encontró pdflatex: compila informe/informe.tex a mano.\n")

# Verificación cifra a cifra contra la copia del repositorio
if (file.exists(file.path(ref, "cifras.tex"))) {
  a <- readLines(file.path(ref, "cifras.tex"))[-1]; b <- readLines("informe/cifras.tex")[-1]
  cat(sprintf("\nCifras del informe idénticas a las del repositorio: %d de %d\n", sum(a %in% b), length(a)))
  if (!setequal(a, b)) { cat("Distintas:\n"); print(setdiff(union(a, b), intersect(a, b))) }
}
if (dir.exists(file.path(ref, "resultados"))) {
  fs <- list.files(file.path(ref, "resultados"), pattern = "\\.csv$", recursive = TRUE)
  dif <- character()
  for (f in fs) {
    x <- data.table::fread(file.path(ref, "resultados", f), sep = ","); y <- data.table::fread(file.path("resultados", f), sep = ",")
    ok <- identical(dim(x), dim(y)) && identical(names(x), names(y)) &&
      all(mapply(function(u, v) if (is.numeric(u)) isTRUE(all.equal(u, v, tolerance = 1e-8)) else identical(as.character(u), as.character(v)), x, y))
    if (!ok) dif <- c(dif, f)
  }
  cat(sprintf("Archivos de resultados iguales a los del repositorio: %d de %d\n", length(fs) - length(dif), length(fs)))
  if (length(dif)) cat("Distintos:", dif, sep = "\n  ")
}
cat("\nTiempo total:", format(round(difftime(Sys.time(), t0, units = "mins"), 1)), "\n")
