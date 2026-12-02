# 22_panel.R — Panel municipio × mes, 2015-01 a 2025-12, con la geografía municipal de 2010.
# Fuentes: SESNSP (incidencia municipal del fuero común), CONAPO (población) y el panel de homicidios del INEGI
# (script 21). Escribe datos/intermedios/panel_resultados_mun_mes.parquet, que usan todas las estimaciones.
source("codigo/comun.R")
suppressMessages({ library(readxl); library(arrow) })
out <- "resultados/extension"; dir.create(out, recursive = TRUE, showWarnings = FALSE)
meses <- c("Enero","Febrero","Marzo","Abril","Mayo","Junio","Julio","Agosto","Septiembre","Octubre","Noviembre","Diciembre")
trat <- fread(file.path(INTER, "tratamiento_extension.csv"), colClasses = c(cvegeo = "character"))
cw <- fread("datos/manuales/crosswalk_municipios.csv", colClasses = "character")
unico <- cw[tipo == "unico", .(cvegeo_nuevo, cvegeo_origen)]

# 1. SESNSP 2015–2025: solo las columnas necesarias; se suman las modalidades por municipio-año-subtipo
X <- fread(CSV_SESNSP, encoding = "Latin-1", select = c("Año", "Cve. Municipio", "Subtipo de delito", meses))
X <- X[`Año` %between% c(2015, 2025), lapply(.SD, sum), by = .(anio = as.integer(`Año`), cvegeo = sprintf("%05d", as.integer(`Cve. Municipio`)), subtipo = `Subtipo de delito`), .SDcols = meses]
X[, subtipo := enc2utf8(subtipo)]   # el archivo viene en Latin-1; los nombres se pasan a UTF-8
invisible(gc())
L <- melt(X, id.vars = c("anio", "cvegeo", "subtipo"), measure.vars = meses, variable.name = "mes_nom", value.name = "conteo")
L[, mes := match(as.character(mes_nom), meses)][, mes_nom := NULL]
rm(X); invisible(gc())
reporta <- unique(L[, .(cvegeo, anio)])
# Claves: geografía 2010, municipio nuevo con un solo origen (se reasigna), o se excluye
L[, clase := fifelse(cvegeo %in% trat$cvegeo, "geografia_2010",
             fifelse(cvegeo %in% unico$cvegeo_nuevo, "nuevo_unico",
             fifelse(cvegeo %in% cw[tipo == "multiple", cvegeo_nuevo], "nuevo_multiple",
             fifelse(cvegeo %in% cw[tipo == "sin_verificar", cvegeo_nuevo], "nuevo_sin_verificar", "no_especificado_u_otros"))))]
excl <- L[clase %in% c("nuevo_multiple", "nuevo_sin_verificar", "no_especificado_u_otros"),
          .(delitos_excluidos = sum(conteo)), by = .(clase, cvegeo, anio)]
fwrite(excl, file.path(out, "sesnsp_claves_excluidas.csv"))
L <- L[clase %in% c("geografia_2010", "nuevo_unico")]
L[unico, on = .(cvegeo = cvegeo_nuevo), cvegeo := i.cvegeo_origen]
L <- L[, .(conteo = sum(conteo)), by = .(cvegeo, anio, mes, subtipo)]

# 2. Rejilla completa; NA (no cero) cuando el municipio no aparece en el archivo de ese año
subt <- sort(unique(L$subtipo))
fwrite(data.table(subtipo = subt), file.path(out, "sesnsp_subtipos.csv"))
P <- merge(CJ(cvegeo = trat$cvegeo, anio = 2015:2025, mes = 1:12, subtipo = subt), L, by = c("cvegeo", "anio", "mes", "subtipo"), all.x = TRUE)
rep10 <- unique(rbind(reporta[cvegeo %in% trat$cvegeo],
                      reporta[cvegeo %in% unico$cvegeo_nuevo][unico, on = .(cvegeo = cvegeo_nuevo), nomatch = 0][, .(cvegeo = cvegeo_origen, anio)]))
rep10[, reporta := TRUE]
P <- merge(P, rep10, by = c("cvegeo", "anio"), all.x = TRUE)
P[is.na(reporta), reporta := FALSE]
P[reporta == TRUE & is.na(conteo), conteo := 0]
stopifnot(P[reporta == FALSE, all(is.na(conteo))])

# 3. Población CONAPO (anual, suma de sexos), con la misma reasignación de municipios nuevos
pob <- suppressMessages(as.data.table(read_excel(XLSX_CONAPO)))
pob <- pob[AÑO %between% c(2015, 2025), .(pob = sum(POB_TOTAL)), by = .(cvegeo = sprintf("%05d", as.integer(CLAVE)), anio = as.integer(AÑO))]
fwrite(data.table(concepto = c("municipios_conapo_2020", "municipios_nuevos_origen_unico", "municipios_nuevos_excluidos"),
                  valor = c(pob[anio == 2020, uniqueN(cvegeo)], nrow(unico), cw[tipo != "unico", .N])),
       file.path(out, "conapo_geografia.csv"))
pob[unico, on = .(cvegeo = cvegeo_nuevo), cvegeo := i.cvegeo_origen]
pob <- pob[cvegeo %in% trat$cvegeo, .(pob = sum(pob)), by = .(cvegeo, anio)]
P <- merge(P, pob, by = c("cvegeo", "anio"), all.x = TRUE)
P <- merge(P, trat[, .(cvegeo, code_state, grupo)], by = "cvegeo")
P[, periodo := sprintf("%04d-%02d", anio, mes)]
cat("Filas:", nrow(P), "| municipios:", uniqueN(P$cvegeo), "| meses:", uniqueN(P$periodo), "| subtipos:", length(subt), "\n")
cat("Municipios sin población CONAPO:", P[is.na(pob), uniqueN(cvegeo)], "\n")

# 4. Municipios sin reporte al SESNSP por grupo y año
falt <- unique(P[, .(cvegeo, grupo, anio, reporta)])[, .(mun_sin_reporte = sum(!reporta)), by = .(grupo, anio)]
fwrite(falt, file.path(out, "sesnsp_municipios_sin_reporte.csv"))
sin_rep <- unique(P[anio %in% 2015:2016 & reporta == FALSE, .(cvegeo, code_state)])
stopifnot(all(sin_rep$code_state == 20))   # todos los municipios sin reporte en 2015–2016 son de Oaxaca

# 5. Balance previo 2015–2018 con medias por municipio de la tasa anual (tratados contra vecinos)
cand <- c("Extorsión", "Robo a transportista", "Secuestro", "Narcomenudeo", "Homicidio doloso")
stopifnot(all(cand %in% subt))
B <- P[anio <= 2018 & grupo %in% c("ducto", "vecino") & subtipo %in% cand & reporta == TRUE]
B <- B[, .(conteo = sum(conteo), pob = pob[1]), by = .(cvegeo, grupo, anio, subtipo)][, tasa := conteo / pob * 1e5]
bal <- dcast(B[, .(media = mean(tasa, na.rm = TRUE), de = sd(tasa, na.rm = TRUE), n_mun = uniqueN(cvegeo)), by = .(subtipo, grupo)],
             subtipo ~ grupo, value.var = c("media", "de", "n_mun"))
bal[, dif_estandarizada := (media_ducto - media_vecino) / sqrt((de_ducto^2 + de_vecino^2) / 2)]
fwrite(bal, file.path(out, "balance_previo_anual_mun.csv")); print(bal)
rm(B); invisible(gc())

# 6. Panel por resultado (datos/manuales/mapeo_resultados.csv): conteos municipio × mes
mp <- fread("datos/manuales/mapeo_resultados.csv", encoding = "UTF-8")
sub_de <- function(r) if (r == "total_fuero_comun") subt else mp[resultado == r, subtipo]
HI <- fread(file.path(INTER, "homicidios_inegi_mun_mes.csv"), colClasses = c(cvegeo = "character"))
stopifnot(nrow(HI) == nrow(trat) * 11 * 12)
R <- unique(P[, .(cvegeo, code_state, grupo, anio, mes, periodo, reporta, pob)])
for (r in mp[fuente %like% "SESNSP", resultado]) {
  s <- sub_de(r); stopifnot(all(s %in% subt))
  z <- P[subtipo %in% s, .(v = if (all(is.na(conteo))) NA_real_ else as.numeric(sum(conteo, na.rm = TRUE))), by = .(cvegeo, anio, mes)]
  setnames(z, "v", r); R <- merge(R, z, by = c("cvegeo", "anio", "mes"))
}
R <- merge(R, HI, by = c("cvegeo", "anio", "mes"), all.x = TRUE)
stopifnot(!anyNA(R$homicidios_inegi))
write_parquet(R, file.path(INTER, "panel_resultados_mun_mes.parquet"))
cat("Panel por resultado:", nrow(R), "filas\n")
