# comun.R — Funciones y constantes que usan todos los scripts.
# Se carga con source("codigo/comun.R") desde la raíz del repositorio.
data.table::setDTthreads(2); fixest::setFixest_nthreads(2); options(mc.cores = 1)
suppressMessages({ library(data.table); library(fixest) })
set.seed(20261122)

if (!file.exists("codigo/comun.R")) stop("Corre los scripts desde la raíz del repositorio.")

# ---- Rutas -------------------------------------------------------------------------------------------
CRUDOS <- "datos/crudos"
INTER  <- "datos/intermedios"
ZIP_ZENODO <- file.path(CRUDOS, "zenodo/3-replication-package.zip")
FINAL_CSV  <- file.path(INTER, "zenodo/final.csv")   # extraído del zip por 01_descarga_datos.R
CSV_SESNSP <- file.path(CRUDOS, "sesnsp/IDM_NM_dic25.csv")
ZIP_CONAPO <- file.path(CRUDOS, "conapo/00_Republica_mexicana.zip")
XLSX_CONAPO <- file.path(INTER, "conapo/2_Gran_Gedad_00_RM.xlsx")   # extraído del zip por 01_descarga_datos.R
DIR_INEGI  <- file.path(CRUDOS, "inegi")
dir.create(INTER, recursive = TRUE, showWarnings = FALSE)

sha_archivo <- function(ruta) digest::digest(file = ruta, algo = "sha256")
md5_archivo <- function(ruta) digest::digest(file = ruta, algo = "md5")
cvegeo <- function(ent, mun) sprintf("%02d%03d", as.integer(ent), as.integer(mun))

# ---- Estimación ----------------------------------------------------------------------------------------
# Corrección de muestra pequeña equivalente a reghdfe de Stata (los EF anidados en el cluster no cuentan en K).
SSC_REGHDFE <- ssc(K.adj = TRUE, K.fixef = "nested", G.adj = TRUE)

# Comparaciones con faltantes como en Stata (missing = +infinito):
#   x == k es FALSO si x falta;  x != k es VERDADERO si x falta.
st_eq <- function(x, k) !is.na(x) & x == k
st_ne <- function(x, k)  is.na(x) | x != k

# Base del paquete de los autores (panel municipal anual 2000–2010).
lee_final <- function() {
  if (!file.exists(FINAL_CSV)) stop("No existe ", FINAL_CSV, ". Corre primero codigo/01_descarga_datos.R")
  d <- fread(FINAL_CSV)
  d[, cvegeo := cvegeo(code_state, code_mun)]
  # Muestra principal del paper: pip_neighbor_NOTAR != 0 & TAR != 1 (Analysis_Code.do, Tabla 2)
  d[, muestra_principal := st_ne(pip_neighbor_NOTAR, 0) & st_ne(TAR, 1)]
  d[, interaction := poliductos * post]
  d[]
}

# Construcción de la variable de ductos de gas del placebo (Analysis_Code.do, Tabla A4):
#   gen gas2 = gas; replace gas2 = . if gas2 == 0
#   replace gas2 = 0 if gas2 == . & pipgas_neighbor_NOTAR == 1 & pip_neighbor_NOTAR == 0 & oleoductos == 0 & oleogasductos == 0 & poliductos == 0
#   replace gas2 = . if gas2 == 1 & (pip_neighbor_NOTAR == 1 | oleoductos == 1 | oleogasductos == 1 | poliductos == 1)
agrega_gas2 <- function(d) {
  d[, gas2 := as.numeric(gas)]
  d[st_eq(gas2, 0), gas2 := NA_real_]
  d[is.na(gas2) & st_eq(pipgas_neighbor_NOTAR, 1) & st_eq(pip_neighbor_NOTAR, 0) & st_eq(oleoductos, 0) &
      st_eq(oleogasductos, 0) & st_eq(poliductos, 0), gas2 := 0]
  d[st_eq(gas2, 1) & (st_eq(pip_neighbor_NOTAR, 1) | st_eq(oleoductos, 1) | st_eq(oleogasductos, 1) | st_eq(poliductos, 1)),
    gas2 := NA_real_]
  d[]
}

# DiD de la ecuación (2) del paper: reghdfe y x if <muestra>, a(code_state#year id) cluster(id)
did_reghdfe <- function(y, datos, x = "interaction") {
  feols(as.formula(paste0(y, " ~ ", x, " | id + code_state^year")), data = datos, cluster = ~id,
        ssc = SSC_REGHDFE, fixef.rm = "singleton")
}
resume_did <- function(m, y, datos, x = "interaction") {
  ct <- coeftable(m)
  data.table(variable = y, coef = unname(ct[x, "Estimate"]), ee = unname(ct[x, "Std. Error"]), p = unname(ct[x, "Pr(>|t|)"]),
             n = nobs(m), n_singletons_quitados = sum(!is.na(datos[[y]]) & !is.na(datos[[x]])) - nobs(m),
             n_clusters = as.integer(fitstat(m, "g")[[1]]), r2 = unname(r2(m, "r2")), r2_within = unname(r2(m, "wr2")))
}
coincide <- function(x, publicado, k = 3) round(x, k) == round(publicado, k)

# Prueba conjunta de que los coeficientes previos son cero, como el `test` de Stata cuando hay restricciones
# colineales: inversa generalizada de V y q = rango(V); F con grados de libertad (q, G - 1).
prueba_conjunta <- function(b, V, G) {
  eg <- eigen(V, symmetric = TRUE); k <- eg$values > 1e-10 * max(eg$values); r <- sum(k)
  Vg <- eg$vectors[, k, drop = FALSE] %*% diag(1 / eg$values[k], r) %*% t(eg$vectors[, k, drop = FALSE])
  Fs <- as.numeric(t(b) %*% Vg %*% b) / r
  list(q = r, gl2 = G - 1, F = Fs, p = pf(Fs, r, G - 1, lower.tail = FALSE))
}

# Event study trimestral con referencia 2018T4 y prueba conjunta de los 15 trimestres previos.
event_study <- function(dt, y, d = "ducto") {
  m <- feols(as.formula(paste0(y, " ~ i(trimestre, ", d, ", ref = \"2018T4\") | cvegeo + code_state^periodo")),
             data = dt, cluster = ~cvegeo, ssc = SSC_REGHDFE, fixef.rm = "singleton")
  ct <- coeftable(m); tri <- sub(paste0("trimestre::(.*):", d), "\\1", rownames(ct))
  pre <- rownames(ct)[tri < "2018T4"]; stopifnot(length(pre) == 15)
  G <- as.integer(fitstat(m, "g")[[1]]); pj <- prueba_conjunta(coef(m)[pre], vcov(m)[pre, pre], G)
  list(es = data.table(trimestre = tri, coef = ct[, 1], ee = ct[, 2], p = ct[, 4]),
       pj = data.table(q = pj$q, gl2 = pj$gl2, F = pj$F, p_conjunta_previos = pj$p, n = nobs(m), municipios = G))
}

# Panel municipio-mes por resultado, con periodo, trimestre y tasas por 100 mil habitantes.
VARS <- c("extorsion", "robo_transportista", "secuestro", "narcomenudeo", "homicidio_doloso", "homicidios_inegi")
lee_panel <- function(vars = VARS) {
  P <- as.data.table(arrow::read_parquet(file.path(INTER, "panel_resultados_mun_mes.parquet")))
  P[, periodo := sprintf("%04d-%02d", anio, mes)]
  P[, trimestre := sprintf("%04dT%d", anio, (mes - 1) %/% 3 + 1)]
  P[, post := as.integer(anio >= 2019)]
  for (v in vars) P[, paste0("t_", v) := get(v) / pob * 1e5]
  P[]
}
