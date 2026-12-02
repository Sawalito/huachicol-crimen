# 25_progresivas_descriptivos.R — Descriptivos previos (Cuadro 1), tasas de emparejamiento de las bases y
# especificaciones progresivas (Cuadro 2): (1) ecuación 2×2 con intercepto, sin efectos fijos; (2) EF de municipio
# y de año-mes; (3) principal, EF de municipio y de entidad × año-mes; (4) la (3) con el control de no vecinos.
source("codigo/comun.R")
out <- "resultados/extension"

P <- lee_panel()
# Emparejamiento de las bases (antes de filtrar grupos)
exc <- fread(file.path(out, "sesnsp_claves_excluidas.csv"))
asignados <- P[, sum(total_fuero_comun, na.rm = TRUE)]; excluidos <- exc[, sum(delitos_excluidos)]
EM <- data.table(concepto = c("sesnsp_delitos_asignados", "sesnsp_delitos_excluidos", "sesnsp_tasa_asignacion",
                              "inegi_hom_asignados_panel", "municipios_sin_pob", "municipio_mes_sin_reporte_sesnsp"),
                 valor = c(asignados, excluidos, asignados / (asignados + excluidos),
                           P[, sum(homicidios_inegi, na.rm = TRUE)], P[is.na(pob), uniqueN(cvegeo)], P[is.na(total_fuero_comun), .N]))
fwrite(EM, file.path(out, "emparejamiento.csv")); print(EM)

P <- P[grupo %in% c("ducto", "vecino", "no_vecino_sin_ducto")]
P[, treat := as.integer(grupo == "ducto")]

# Descriptivos previos (2015-01 a 2018-12) y diferencias estandarizadas
pre <- P[anio <= 2018]
D <- rbindlist(lapply(c(paste0("t_", VARS), "pob"), function(y) {
  s <- pre[, .(media = mean(get(y), na.rm = TRUE), de = sd(get(y), na.rm = TRUE), n_mun = uniqueN(cvegeo), n_obs = sum(!is.na(get(y)))), by = grupo]
  s[, variable := y]; s }))
D <- dcast(D, variable ~ grupo, value.var = c("media", "de", "n_mun", "n_obs"))
D[, dif_est_vecino := (media_ducto - media_vecino) / sqrt((de_ducto^2 + de_vecino^2) / 2)]
D[, dif_est_no_vecino := (media_ducto - media_no_vecino_sin_ducto) / sqrt((de_ducto^2 + de_no_vecino_sin_ducto^2) / 2)]
fwrite(D, file.path(out, "descriptivos_previos.csv")); rm(pre); invisible(gc())

# Especificaciones progresivas
est <- function(f, dt) feols(f, data = dt, cluster = ~cvegeo, ssc = SSC_REGHDFE, fixef.rm = "singleton")
V <- P[grupo %in% c("ducto", "vecino")]; N <- P[grupo %in% c("ducto", "no_vecino_sin_ducto")]
S <- list()
for (v in VARS) {
  y <- paste0("t_", v); sdp <- V[treat == 1 & anio <= 2018, sd(get(y), na.rm = TRUE)]
  specs <- list(c1_sin_ef = list(as.formula(paste0(y, " ~ treat + post + treat:post")), V),
                c2_ef_mun_mes = list(as.formula(paste0(y, " ~ treat:post | cvegeo + periodo")), V),
                c3_principal = list(as.formula(paste0(y, " ~ treat:post | cvegeo + code_state^periodo")), V),
                c4_no_vecinos = list(as.formula(paste0(y, " ~ treat:post | cvegeo + code_state^periodo")), N))
  for (k in names(specs)) {
    m <- est(specs[[k]][[1]], specs[[k]][[2]]); ct <- coeftable(m)
    S[[length(S) + 1]] <- data.table(resultado = v, columna = k, coef = ct["treat:post", 1], ee = ct["treat:post", 2], p = ct["treat:post", 4],
      intercepto = if ("(Intercept)" %in% rownames(ct)) ct["(Intercept)", 1] else NA_real_, n = nobs(m),
      municipios = as.integer(fitstat(m, "g")[[1]]), de_previa_tratados = sdp, coef_en_de = ct["treat:post", 1] / sdp,
      mde_en_de = 2.8 * ct["treat:post", 2] / sdp)
    rm(m)
  }
  invisible(gc())
}
S <- rbindlist(S)
# Las columnas (3) y (4) deben ser idénticas a las estimaciones del script 23
R <- fread(file.path(out, "did_resultados.csv"))
chk <- function(col, esp) { z <- merge(S[columna == col, .(resultado, coef)], R[especificacion == esp, .(resultado, c2 = coef)], by = "resultado")
  stopifnot(nrow(z) == 6, max(abs(z$coef - z$c2)) < 1e-10) }
chk("c3_principal", "principal"); chk("c4_no_vecinos", "rob_control_no_vecinos")
fwrite(S, file.path(out, "progresivas.csv"))
print(S[, .(resultado, columna, coef = round(coef, 4), ee = round(ee, 4), p = round(p, 3), n)])
