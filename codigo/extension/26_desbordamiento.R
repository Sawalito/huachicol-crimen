# 26_desbordamiento.R — Desbordamiento hacia los vecinos: los 347 vecinos sin ducto hacen de "tratados" y los
# 1,772 no vecinos sin ducto de control (ecuación 2 del informe con Vecino_i en lugar de Treat_i), más su event
# study trimestral y el balance previo. Análisis definido después de ver los resultados principales.
source("codigo/comun.R")
out <- "resultados/extension"
P <- lee_panel()[grupo %in% c("vecino", "no_vecino_sin_ducto")]
P[, vecino := as.integer(grupo == "vecino")]
tam <- P[, .(municipios = uniqueN(cvegeo)), by = grupo]; print(tam)
stopifnot(tam[grupo == "vecino", municipios] == 347L, tam[grupo == "no_vecino_sin_ducto", municipios] == 1772L)

# Balance previo 2015–2018: media por municipio de la tasa mensual y de la población
M <- P[anio <= 2018, c(lapply(.SD, function(x) mean(x, na.rm = TRUE)), list(pob = mean(pob))), by = .(cvegeo, vecino), .SDcols = paste0("t_", VARS)]
bal <- rbindlist(lapply(c(paste0("t_", VARS), "pob"), function(v) {
  a <- M[vecino == 1, get(v)]; b <- M[vecino == 0, get(v)]
  data.table(variable = sub("^t_", "", v), media_vecinos = mean(a, na.rm = TRUE), media_no_vecinos = mean(b, na.rm = TRUE),
             dif_estandarizada = (mean(a, na.rm = TRUE) - mean(b, na.rm = TRUE)) / sqrt((sd(a, na.rm = TRUE)^2 + sd(b, na.rm = TRUE)^2) / 2))
}))
fwrite(bal, file.path(out, "desbordamiento_balance_previo.csv")); rm(M)

# DiD
R <- rbindlist(lapply(VARS, function(v) {
  y <- paste0("t_", v)
  m <- feols(as.formula(paste0(y, " ~ vecino:post | cvegeo + code_state^periodo")), data = P, cluster = ~cvegeo,
             ssc = SSC_REGHDFE, fixef.rm = "singleton")
  ct <- coeftable(m)
  data.table(resultado = v, coef = ct[1, 1], ee = ct[1, 2], p = ct[1, 4], mde = 2.8 * ct[1, 2], n = nobs(m),
             municipios = as.integer(fitstat(m, "g")[[1]]), media_previa_vecinos = P[vecino == 1 & anio <= 2018, mean(get(y), na.rm = TRUE)])
}))
fwrite(R, file.path(out, "desbordamiento_did.csv")); print(R)

# Event study trimestral, referencia 2018T4
ES <- list(); PJ <- list()
for (v in VARS) {
  e <- event_study(P, paste0("t_", v), d = "vecino")
  ES[[v]] <- cbind(resultado = v, e$es); PJ[[v]] <- cbind(resultado = v, e$pj); invisible(gc())
}
fwrite(rbindlist(ES), file.path(out, "desbordamiento_event_study.csv")); fwrite(rbindlist(PJ), file.path(out, "desbordamiento_prueba_previos.csv"))
print(rbindlist(PJ))
