# 12_placebo_gas.R — Caso original (2006): placebo con ductos de gas (Tabla A4 del apéndice en línea del paper).
# Re-implementación del bloque TABLE A.4 de Analysis_Code.do. El paper no imprime estos números: se comparan con
# la salida de Stata que los autores incluyen en su paquete (Results/table_a4.txt).
source("codigo/comun.R")
out <- "resultados/replicacion"; dir.create(out, recursive = TRUE, showWarnings = FALSE)

d <- agrega_gas2(lee_final())
d[, interaction_gas := gas2 * post]
s <- d[st_ne(pipgas_neighbor_NOTAR, 0) & st_ne(TAR, 1)]   # if pipgas_neighbor_NOTAR!=0 & TAR!=1
columnas <- c("cartel_ext", "trad_prob", "new_prob", "type_2", "type_3", "type_4", "type_5", "type_6", "type_7")
modelos <- lapply(columnas, did_reghdfe, datos = s, x = "interaction_gas"); names(modelos) <- columnas
res <- rbindlist(Map(resume_did, modelos, columnas, MoreArgs = list(datos = s, x = "interaction_gas")))
res[, col := 1:9]
if (any(res$n != 6072L)) stop("N del placebo distinto del de los autores (6,072)")
aut <- data.table(col = 1:9,
                  coef_aut = c(0.023, 0.023, 0.031, -0.011, 0.002, -0.015, 0.015, 0.005, 0.027),
                  ee_aut = c(0.026, 0.020, 0.025, 0.012, 0.008, 0.017, 0.010, 0.013, 0.012),
                  r2_aut = c(0.610, 0.516, 0.530, 0.273, 0.271, 0.273, 0.293, 0.282, 0.334), n_aut = 6072L)
cmp <- merge(res, aut, by = "col")
cmp[, `:=`(coef_ok = coincide(coef, coef_aut), ee_ok = coincide(ee, ee_aut), r2_ok = coincide(r2, r2_aut), n_ok = n == n_aut)]
fwrite(cmp, file.path(out, "placebo_gas_comparacion.csv"))
print(cmp[, .(col, variable, coef = round(coef, 4), coef_aut, ee = round(ee, 4), ee_aut, p = round(p, 3), coef_ok, ee_ok)])
