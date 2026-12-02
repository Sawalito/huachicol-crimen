# 27_desbordamiento_tercil.R — El DiD de desbordamiento con efectos fijos de tercil de población × mes, para separar
# el desbordamiento de tendencias distintas por tamaño de municipio. Terciles de la población de 2018 de vecinos y
# no vecinos juntos. Análisis definido después de ver los resultados principales.
source("codigo/comun.R")
out <- "resultados/extension"
P <- lee_panel()[grupo %in% c("vecino", "no_vecino_sin_ducto")]
P[, vecino := as.integer(grupo == "vecino")]
p18 <- unique(P[anio == 2018, .(cvegeo, vecino, pob18 = pob)])
stopifnot(nrow(p18) == 347 + 1772, uniqueN(p18$cvegeo) == nrow(p18))
q <- quantile(p18$pob18, c(1/3, 2/3), type = 7)
p18[, tercil := as.integer(cut(pob18, c(-Inf, q, Inf), right = TRUE, include.lowest = TRUE))]
P <- merge(P, p18[, .(cvegeo, tercil)], by = "cvegeo")
R <- rbindlist(lapply(VARS, function(v) {
  m <- feols(as.formula(paste0("t_", v, " ~ vecino:post | cvegeo + code_state^periodo + tercil^periodo")), data = P,
             cluster = ~cvegeo, ssc = SSC_REGHDFE, fixef.rm = "singleton")
  ct <- coeftable(m)
  data.table(resultado = v, coef = ct[1, 1], ee = ct[1, 2], p = ct[1, 4], n = nobs(m), municipios = as.integer(fitstat(m, "g")[[1]]),
             corte_q1 = q[1], corte_q2 = q[2])
}))
fwrite(R, file.path(out, "desbordamiento_tercil_did.csv")); print(R)
