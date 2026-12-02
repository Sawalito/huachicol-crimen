# 11_figura5_event_study.R — Caso original (2006): Figura 5 de Battiston et al. (2024), ecuación (3), 9 paneles,
# y prueba conjunta de que los coeficientes previos (2000–2005) son cero. Re-implementación del bloque FIGURE 5:
#   reghdfe y 1.poliductos##b2006.year if pip_neighbor_NOTAR!=0 & TAR!=1, a(id i.code_state#b2006.year) cluster(id)
#   test 1.poliductos#2000.year ... 1.poliductos#2005.year
# El `test` de Stata descarta las restricciones colineales: se usa la inversa generalizada y q = rango.
source("codigo/comun.R")
out <- "resultados/replicacion"; dir.create(out, recursive = TRUE, showWarnings = FALSE)

s <- lee_final()[muestra_principal == TRUE]
columnas <- c("cartel_ext", "trad_prob", "new_prob", "type_2", "type_3", "type_4", "type_5", "type_6", "type_7")
pre <- paste0("year::", 2000:2005, ":poliductos")
coefs <- list(); pruebas <- list()
for (k in seq_along(columnas)) {
  y <- columnas[k]
  m <- feols(as.formula(paste0(y, " ~ i(year, poliductos, ref = 2006) | id + code_state^year")),
             data = s, cluster = ~id, ssc = SSC_REGHDFE, fixef.rm = "singleton")
  b <- coef(m); V <- vcov(m); stopifnot(all(pre %in% names(b)))
  G <- as.integer(fitstat(m, "g")[[1]]); pj <- prueba_conjunta(b[pre], V[pre, pre], G)
  pruebas[[y]] <- data.table(panel = letters[k], variable = y, rango_V_previos = pj$q, F_rango = pj$F, p_rango = pj$p,
                             p_sidak_rango = 1 - (1 - pj$p)^9, gl2 = pj$gl2, n = nobs(m))
  ct <- coeftable(m); z99 <- qt(0.995, df = G - 1)
  coefs[[y]] <- rbind(
    data.table(panel = letters[k], variable = y, year = as.integer(sub("year::(\\d+):poliductos", "\\1", rownames(ct))),
               coef = ct[, 1], ee = ct[, 2], li99 = ct[, 1] - z99 * ct[, 2], ls99 = ct[, 1] + z99 * ct[, 2]),
    data.table(panel = letters[k], variable = y, year = 2006L, coef = 0, ee = NA_real_, li99 = NA_real_, ls99 = NA_real_))
}
# Valores p publicados en la nota de la Figura 5 (sin ajuste y con Šidák)
pub <- data.table(panel = letters[1:9],
                  p_pub = c(0.101, 0.005, 0.346, 0.030, 0.597, 0.300, 0.245, 0.021, 0.266),
                  p_sidak_pub = c(0.616, 0.040, 0.978, 0.243, 1.000, 0.959, 0.920, 0.172, 0.938))
cmp <- merge(rbindlist(pruebas), pub, by = "panel")
cmp[, `:=`(p_rango_ok = coincide(p_rango, p_pub), p_sidak_rango_ok = coincide(p_sidak_rango, p_sidak_pub))]
fwrite(cmp, file.path(out, "fig5_pruebas_conjuntas.csv"))
fwrite(rbindlist(coefs)[order(panel, year)], file.path(out, "fig5_coeficientes.csv"))
print(cmp[, .(panel, variable, rango = rango_V_previos, p_rango = round(p_rango, 4), p_pub, p_rango_ok, p_sidak_rango_ok)])
cat("Valores p iguales al paper (3 decimales):", sum(cmp$p_rango_ok), "/ 9; Šidák:", sum(cmp$p_sidak_rango_ok), "/ 9\n")
