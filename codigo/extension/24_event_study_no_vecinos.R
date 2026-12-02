# 24_event_study_no_vecinos.R — Event study trimestral de los tratados contra el control alternativo de no vecinos
# (misma ecuación y referencia que el script 23; cambia solo la muestra).
source("codigo/comun.R")
out <- "resultados/extension"
P <- lee_panel()[grupo %in% c("ducto", "no_vecino_sin_ducto")]
P[, ducto := as.integer(grupo == "ducto")]
stopifnot(P[ducto == 1, uniqueN(cvegeo)] == 259, P[ducto == 0, uniqueN(cvegeo)] == 1772)
ES <- list(); PJ <- list()
for (v in VARS) {
  e <- event_study(P, paste0("t_", v))
  ES[[v]] <- cbind(resultado = v, e$es); PJ[[v]] <- cbind(resultado = v, e$pj); invisible(gc())
}
fwrite(rbindlist(ES), file.path(out, "event_study_no_vecinos.csv")); fwrite(rbindlist(PJ), file.path(out, "prueba_previos_no_vecinos.csv"))
print(rbindlist(PJ))
