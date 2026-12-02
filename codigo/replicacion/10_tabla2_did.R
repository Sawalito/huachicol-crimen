# 10_tabla2_did.R — Caso original (2006): Tabla 2 de Battiston et al. (2024), ecuación (2), 9 columnas.
# Re-implementación en R del bloque TABLE 2 de Analysis_Code.do (paquete de Zenodo):
#   reghdfe y interaction if pip_neighbor_NOTAR!=0 & TAR!=1, a(code_state#year id i.year) cluster(id)
# (el efecto fijo de año es redundante con estado × año). Se compara con lo publicado en el paper (p. 2699).
source("codigo/comun.R")
out <- "resultados/replicacion"; dir.create(out, recursive = TRUE, showWarnings = FALSE)

d <- lee_final()
s <- d[muestra_principal == TRUE]
n_mun <- s[, .(n = uniqueN(id)), by = poliductos][order(-poliductos)]
n_obs <- s[!is.na(cartel_ext), .N]
if (!identical(n_mun$n, c(259L, 347L)) || n_obs != 6666L)
  stop("La muestra no coincide con el paper (259 + 347 municipios, N = 6,666)")

columnas <- c("cartel_ext", "trad_prob", "new_prob", "type_2", "type_3", "type_4", "type_5", "type_6", "type_7")
etiquetas <- c("Al menos un cártel", "Al menos un establecido", "Al menos un retador", "Un establecido",
               "Dos o más establecidos", "Un retador", "Dos o más retadores", "Un establecido y un retador", "Otras combinaciones")
modelos <- lapply(columnas, did_reghdfe, datos = s); names(modelos) <- columnas
res <- rbindlist(Map(resume_did, modelos, columnas, MoreArgs = list(datos = s)))
res[, `:=`(col = seq_len(.N), etiqueta = etiquetas)]
# Valor base 2006: media en municipios con ducto y sin TAR en 2006 (como el do-file)
res[, base_2006 := round(sapply(columnas, function(v) d[year == 2006 & poliductos == 1 & st_ne(TAR, 1), mean(get(v), na.rm = TRUE)]), 2)]

# Valores publicados en la Tabla 2 del paper (p. 2699)
pub <- data.table(col = 1:9,
  coef_pub = c(0.065, 0.013, 0.069, 0.002, -0.006, 0.052, 0.000, 0.011, 0.006),
  ee_pub   = c(0.026, 0.022, 0.025, 0.012, 0.007, 0.016, 0.009, 0.016, 0.014),
  r2_pub   = c(0.629, 0.604, 0.536, 0.250, 0.273, 0.241, 0.312, 0.331, 0.403),
  base_pub = c(0.2, 0.16, 0.1, 0.07, 0.02, 0.03, 0.01, 0.05, 0.01), n_pub = 6666L)
cmp <- merge(res, pub, by = "col")
cmp[, `:=`(coef_ok = coincide(coef, coef_pub), ee_ok = coincide(ee, ee_pub), r2_ok = coincide(r2, r2_pub),
           n_ok = n == n_pub, base_ok = abs(base_2006 - base_pub) < 1e-9)]
setcolorder(cmp, c("col", "etiqueta", "variable"))
fwrite(cmp, file.path(out, "tabla2_comparacion.csv"))
print(cmp[, .(col, variable, coef = round(coef, 4), coef_pub, ee = round(ee, 4), ee_pub, n, base_2006, coef_ok, ee_ok, r2_ok)])
cat("Coeficientes iguales al paper (3 decimales):", sum(cmp$coef_ok), "/ 9; EE iguales:", sum(cmp$ee_ok), "/ 9\n")
