# 30_cifras_tablas_figuras.R — Escribe todas las cifras del informe (informe/cifras.tex, una macro \newcommand por
# cifra), sus cuadros (informe/tablas/*.tex) y sus figuras (informe/fig/*.png). Solo lee los archivos de resultados/
# y datos/manuales/: no estima nada. Cada afirmación del texto que depende de un resultado tiene un stopifnot, de modo
# que si un número cambia y la frase deja de ser cierta, el script se detiene.
source("codigo/comun.R")
dir.create("informe/tablas", recursive = TRUE, showWarnings = FALSE); dir.create("informe/fig", recursive = TRUE, showWarnings = FALSE)
rr <- function(f) fread(file.path("resultados/replicacion", f)); re <- function(f) fread(file.path("resultados/extension", f))
neg <- function(s) gsub("-", "\\\\textminus ", s)
f1 <- function(x) neg(sprintf("%.1f", x)); f2 <- function(x) neg(sprintf("%.2f", x))
f3 <- function(x) neg(sprintf("%.3f", x)); f4 <- function(x) neg(sprintf("%.4f", x))
mil <- function(x) format(round(x), big.mark = ",", scientific = FALSE, trim = TRUE)
M <- character()
mac <- function(nombre, valor) {
  stopifnot(grepl("^[A-Za-z]+$", nombre), length(valor) == 1, !is.na(valor), nzchar(valor))
  if (any(startsWith(M, paste0("\\newcommand{\\", nombre, "}")))) stop("Macro duplicada: ", nombre)
  M <<- c(M, sprintf("\\newcommand{\\%s}{%s}", nombre, valor))
}
estrella <- function(p) ifelse(p < 0.01, "$^{***}$", ifelse(p < 0.05, "$^{**}$", ifelse(p < 0.1, "$^{*}$", "")))
nom <- c(extorsion = "Extorsión", robo_transportista = "Robo a transportista", secuestro = "Secuestro",
         narcomenudeo = "Narcomenudeo", homicidio_doloso = "Homicidio doloso", homicidios_inegi = "Homicidios INEGI")
cod <- c(extorsion = "Ext", robo_transportista = "Rtr", secuestro = "Sec", narcomenudeo = "Nar", homicidio_doloso = "Hom", homicidios_inegi = "Ine")
PRIN <- VARS[1:5]

# ---- Insumos ------------------------------------------------------------------------------------------------
T2 <- rr("tabla2_comparacion.csv"); F5p <- rr("fig5_pruebas_conjuntas.csv"); F5c <- rr("fig5_coeficientes.csv"); GA <- rr("placebo_gas_comparacion.csv")
TAM <- re("tamanos_muestra.csv"); R <- re("did_resultados.csv"); P0 <- R[especificacion == "principal"]
ESv <- re("event_study_vecinos.csv"); PJv <- re("prueba_previos_vecinos.csv")
ESn <- re("event_study_no_vecinos.csv"); PJn <- re("prueba_previos_no_vecinos.csv")
ESc <- re("desbordamiento_event_study.csv"); PJc <- re("desbordamiento_prueba_previos.csv"); Dc <- re("desbordamiento_did.csv")
Tc <- re("desbordamiento_tercil_did.csv"); Bc <- re("desbordamiento_balance_previo.csv")
DS <- re("descriptivos_previos.csv"); SP <- re("progresivas.csv"); EM <- re("emparejamiento.csv")
FI <- re("inegi_faltantes_homicidios.csv"); SR <- re("sesnsp_municipios_sin_reporte.csv"); ST <- fread("resultados/extension/sesnsp_subtipos.csv", sep = ",", header = TRUE)
BA <- re("balance_previo_anual_mun.csv"); CAL <- fread("datos/manuales/calendario_plan.csv", encoding = "UTF-8")
rob <- function(esp, v) R[especificacion == esp & resultado == v]

# ---- 1. Diseño, muestra y fechas ----------------------------------------------------------------------------
stopifnot(TAM[muestra == "principal", tratados] == 259, TAM[muestra == "principal", municipios - tratados] == 347)
mac("nTratados", mil(TAM[muestra == "principal", tratados])); mac("nVecinos", mil(TAM[muestra == "principal", municipios - tratados]))
mac("nNoVecinosCtl", mil(TAM[muestra == "no_vecinos", municipios - tratados]))
tris <- sort(unique(ESv$trimestre)); todos <- sort(as.vector(outer(2015:2025, 1:4, function(a, q) sprintf("%dT%d", a, q))))
ref <- setdiff(todos, tris); stopifnot(length(ref) == 1, ref == "2018T4", min(tris) == "2015T1", max(tris) == "2025T4")
mac("RefES", ref); mac("IniPanel", "2015-01"); mac("FinPanel", "2025-12"); mac("IniPost", "2019-01")
stopifnot(min(tris[tris > ref]) == "2019T1")
mac("nMeses", length(todos) * 3)                                    # 132 meses
mes_ab <- c("ene", "feb", "mar", "abr", "may", "jun", "jul", "ago", "sep", "oct", "nov", "dic")
ini <- CAL[startsWith(evento, "Inicio de operación del plan")]; stopifnot(nrow(ini) == 1)
d <- as.Date(ini$fecha); mac("FechaInicioPlan", sprintf("%d-%s-%s", as.integer(format(d, "%d")), mes_ab[as.integer(format(d, "%m"))], format(d, "%Y")))
pip <- CAL[startsWith(evento, "Distribución por pipas")]; stopifnot(nrow(pip) == 1)
mac("nPipas", sub(".* de ([0-9,]+) autotanques$", "\\1", pip$evento))

# ---- 2. Datos -----------------------------------------------------------------------------------------------
mac("nSubtipos", nrow(ST))
mac("nSinReporte", mil(SR[anio == 2015, sum(mun_sin_reporte)]))
mac("nSinRepTrat", SR[anio == 2015 & grupo == "ducto", mun_sin_reporte]); mac("nSinRepVec", SR[anio == 2015 & grupo == "vecino", mun_sin_reporte])
mac("EmpSesTasa", sprintf("%.1f", 100 * EM[concepto == "sesnsp_tasa_asignacion", valor]))
mac("EmpSesAsig", mil(EM[concepto == "sesnsp_delitos_asignados", valor])); mac("EmpSesExc", mil(EM[concepto == "sesnsp_delitos_excluidos", valor]))
CG <- re("conapo_geografia.csv"); mac("nMunConapo", mil(CG[concepto == "municipios_conapo_2020", valor]))
totI <- sum(FI$total); mac("EmpIneTot", mil(totI)); mac("EmpIneTasa", sprintf("%.1f", 100 * EM[concepto == "inegi_hom_asignados_panel", valor] / totI))
mac("EmpSinRepMM", mil(EM[concepto == "municipio_mes_sin_reporte_sesnsp", valor]))
stopifnot(EM[concepto == "municipios_sin_pob", valor] == 0)       # "la población se asigna a todos los municipios"
pobT <- DS[variable == "pob"]
mac("PobTratTotal", sprintf("%.1f", pobT$media_ducto * pobT$n_mun_ducto / 1e6))
# Balance: diferencias estandarizadas
dv <- DS[variable %in% paste0("t_", VARS)]
stopifnot(all(abs(dv$dif_est_vecino) < 0.1))                       # "menores a 0.1 en todos los delitos"
b5 <- BA[subtipo %in% c("Extorsión", "Robo a transportista", "Secuestro", "Narcomenudeo", "Homicidio doloso")]; stopifnot(nrow(b5) == 5)
mac("BalMunMax", sprintf("%.2f", max(b5$dif_estandarizada))); mac("BalPobTV", sprintf("%.3f", pobT$dif_est_vecino))
mayores <- paste0("t_", c("extorsion", "robo_transportista", "secuestro", "narcomenudeo"))
stopifnot(all(abs(DS[variable %in% c(mayores, "pob"), dif_est_no_vecino]) > abs(DS[variable %in% c(mayores, "pob"), dif_est_vecino])),
          pobT$media_no_vecino_sin_ducto < pobT$media_vecino)       # "mayores ... no vecinos son municipios más chicos"
e1 <- SP[resultado == "extorsion" & columna == "c1_sin_ef"]; de <- DS[variable == "t_extorsion"]
stopifnot(abs(e1$intercepto - de$media_vecino) < 1e-8, de$media_ducto > de$media_vecino)
mac("ExtBetaCero", sprintf("%.3f", e1$intercepto)); mac("ExtBetaUno", sprintf("%.3f", de$media_ducto - de$media_vecino))

# ---- 3. Caso original (2006) ---------------------------------------------------------------------------------
stopifnot(all(T2$coef_ok), all(T2$ee_ok), all(T2$n_ok), all(T2$base_ok), all(F5p$p_rango_ok), all(GA$coef_ok), all(GA$ee_ok), T2[col == 1, n_clusters] == 606)
mac("RepAnioIni", min(F5c$year)); mac("RepAnioFin", max(F5c$year))
mac("RepCoefTres", f3(T2[col == 3, coef])); mac("UnoEETres", f3(T2[col == 3, ee])); mac("BaseTres", sprintf("%.2f", T2[col == 3, base_2006]))
mac("RepCoefDos", f3(T2[col == 2, coef])); mac("UnoPrevDos", f3(F5p[panel == "b", p_rango])); stopifnot(F5p[panel == "b", p_rango] < 0.05); mac("UnoPrevTres", f3(F5p[panel == "c", p_rango]))
stopifnot(T2[col == 3, p] < 0.05, T2[col == 2, p] > 0.05, F5p[panel == "c", p_rango] > 0.05)   # retadores suben; establecidos no
stopifnot(all(GA[col %in% 1:3, p] > 0.05))                                                       # "el placebo de gas no detecta efectos"

# ---- 4. Resultado principal y especificaciones progresivas ---------------------------------------------------
pp <- P0[resultado %in% PRIN]; stopifnot(nrow(pp) == 5, all(pp$p > 0.05))   # "ningún delito es significativo al 5 %"
mac("CoefExt", f4(P0[resultado == "extorsion", coef])); mac("CoefRtr", f4(P0[resultado == "robo_transportista", coef]))
mac("PRtr", f3(P0[resultado == "robo_transportista", p]))
mac("pBonfMin", f3(min(pp$p_bonferroni)))
nvB <- function(v) rob("rob_control_no_vecinos", v)$p_bonferroni
stopifnot(nvB("extorsion") < 0.05, nvB("homicidio_doloso") > 0.05)   # "con Bonferroni, la extorsión sigue significativa y el homicidio no"
mac("NVpBonfExt", f3(nvB("extorsion"))); mac("NVpBonfHom", f3(nvB("homicidio_doloso")))
mac("MDEminPct", f1(min(100 * pp$mde / pp$media_previa_tratados))); mac("MDEmaxPct", f1(max(100 * pp$mde / pp$media_previa_tratados)))
stopifnot(uniqueN(pp$n) == 1); mac("NobsPrincipal", mil(pp$n[1]))
sec <- P0[rol == "secundario" & p < 0.05]; stopifnot(setequal(sec$resultado, c("robo_negocio", "total_fuero_comun")))
mac("PRobNeg", f3(P0[resultado == "robo_negocio", p])); mac("PTotFC", f3(P0[resultado == "total_fuero_comun", p]))
c1 <- SP[columna == "c1_sin_ef"]; c3 <- SP[columna == "c3_principal"]
baja <- c("extorsion", "robo_transportista", "narcomenudeo")
stopifnot(all(c3[match(baja, resultado), coef] < c1[match(baja, resultado), coef]))           # "los coeficientes ... bajan"
stopifnot(all(abs(c3[resultado %in% PRIN, coef_en_de]) < 0.11))                                # "menores a 0.11 sigma"
mac("MDEsigMin", f2(min(c3[resultado %in% PRIN, mde_en_de]))); mac("MDEsigMax", f2(max(c3[resultado %in% PRIN, mde_en_de])))

# ---- 5. Control de no vecinos ---------------------------------------------------------------------------------
nv <- R[especificacion == "rob_control_no_vecinos" & resultado %in% PRIN & p < 0.05]
stopifnot(setequal(nv$resultado, c("extorsion", "homicidio_doloso")), all(nv$coef > 0))
mac("NVcoefExt", f4(rob("rob_control_no_vecinos", "extorsion")$coef)); mac("NVpExt", f3(rob("rob_control_no_vecinos", "extorsion")$p))
mac("NVcoefHom", f4(rob("rob_control_no_vecinos", "homicidio_doloso")$coef)); mac("NVpHom", f3(rob("rob_control_no_vecinos", "homicidio_doloso")$p))
nvI <- rob("rob_control_no_vecinos", "homicidios_inegi"); stopifnot(nvI$coef > 0); mac("NVpIne", f3(nvI$p))
nvE <- rob("rob_control_no_vecinos", "extorsion"); pctE <- 100 * nvE$coef / nvE$media_previa_tratados
stopifnot(pctE > 100 / 3 - 5, pctE < 100 / 3 + 5)                                              # "alrededor de un tercio"
mac("NVpctExt", sprintf("%.1f", pctE))
e4 <- SP[resultado == "extorsion" & columna == "c4_no_vecinos"]; k <- pobT$media_ducto * pobT$n_mun_ducto / 1e5 * 12
mac("ExtNVsigma", f2(e4$coef_en_de)); mac("ExtSD", sprintf("%.2f", e4$de_previa_tratados))
mac("ExtAnualExtra", mil(e4$coef * k)); mac("ExtAnualLo", mil((e4$coef - 1.96 * e4$ee) * k)); mac("ExtAnualHi", mil((e4$coef + 1.96 * e4$ee) * k))

# ---- 6. Tendencias previas ------------------------------------------------------------------------------------
stopifnot(all(PJv$q == 15), all(PJn$q == 15)); mac("qPrev", 15)
for (v in c("extorsion", "robo_transportista", "narcomenudeo", "homicidio_doloso")) mac(paste0("pPrev", cod[[v]]), f3(PJv[resultado == v, p_conjunta_previos]))
for (v in c("extorsion", "robo_transportista", "homicidio_doloso")) mac(paste0("NVpPrev", cod[[v]]), f3(PJn[resultado == v, p_conjunta_previos]))
# "la extorsión es el único efecto significativo que pasa la prueba con los dos controles"
pasa <- intersect(PJv[p_conjunta_previos > 0.05, resultado], PJn[p_conjunta_previos > 0.05, resultado])
stopifnot(identical(intersect(nv$resultado, pasa), "extorsion"), PJn[resultado == "homicidio_doloso", p_conjunta_previos] < 0.05,
          PJn[resultado == "robo_transportista", p_conjunta_previos] < 0.05, PJv[resultado == "robo_transportista", p_conjunta_previos] < 0.1)
rt <- ESv[resultado == "robo_transportista"]
mac("RtrPreIni", f2(mean(rt[trimestre < "2016T1", coef]))); mac("RtrPost", f2(mean(rt[trimestre > "2018T4", coef])))
stopifnot(rt[trimestre > "2018T4", all(coef < 0)]); mac("RtrPostNeg", rt[trimestre > "2018T4", .N])   # "los 28 coeficientes ... son negativos"
stopifnot(abs(mean(rt[trimestre > "2018T4", coef]) - mean(rt[substr(trimestre, 1, 4) == "2017", coef])) < 0.1)   # "un nivel similar al de 2017"

# ---- 7. Desbordamiento ----------------------------------------------------------------------------------------
cE <- Dc[resultado == "extorsion"]; cH <- Dc[resultado == "homicidio_doloso"]
stopifnot(cE$coef > 0, cE$p < 0.05, cH$coef > 0, cH$p > 0.05, cH$p < 0.1, all(Dc[resultado %in% c("robo_transportista", "secuestro", "narcomenudeo"), p] > 0.1))
mac("ContExtCoef", f4(cE$coef)); mac("ContExtP", f3(cE$p)); mac("ContHomCoef", f4(cH$coef)); mac("ContHomP", f3(cH$p))
mac("ContExtPct", sprintf("%.0f", 100 * cE$coef / cE$media_previa_vecinos)); mac("ContHomPct", sprintf("%.0f", 100 * cH$coef / cH$media_previa_vecinos))
mac("ContExtPrev", f3(PJc[resultado == "extorsion", p_conjunta_previos])); mac("ContHomPrev", f3(PJc[resultado == "homicidio_doloso", p_conjunta_previos]))
stopifnot(PJc[resultado %in% c("extorsion", "homicidio_doloso"), all(p_conjunta_previos > 0.05)])
tE <- Tc[resultado == "extorsion"]; stopifnot(tE$coef > 0, tE$p < 0.05)
mac("TerExtCoef", f4(tE$coef)); mac("TerExtP", f3(tE$p))
nV <- TAM[muestra == "principal", municipios - tratados]; nN <- TAM[muestra == "no_vecinos", municipios - tratados]
mac("nContVec", mil(nV)); mac("nContNoVec", mil(nN)); stopifnot(cE$municipios == nV + nN); mac("ContMun", mil(cE$municipios))
ce <- ESc[resultado == "extorsion"]; pre <- ce[trimestre < "2018T4"]; stopifnot(nrow(pre) == 15)
stopifnot(pre[p < 0.05, .N] == 0)                                                              # "ninguno significativo al 5 %"
mac("DesbPreIni", f2(mean(pre[substr(trimestre, 1, 4) == "2015", coef]))); mac("DesbPreFin", f2(mean(pre[substr(trimestre, 1, 4) == "2018", coef])))
mac("DesbPreMedia", f2(mean(pre$coef))); mac("DesbPrePos", pre[coef > 0, .N])
mac("DesbPostMenosPre", f2(mean(ce[trimestre > "2018T4", coef]) - mean(pre$coef)))

# ---- 8. Robusteces --------------------------------------------------------------------------------------------
otras <- c("rob_excluye_2020T2_2021T2", "rob_incluye_TAR", "placebo_ductos_gas")
stopifnot(all(R[especificacion %in% otras, p] > 0.05))                                          # no cambian conclusiones; gas no rechaza
pf <- R[especificacion == "placebo_fecha_2017" & p < 0.05]; stopifnot(setequal(pf$resultado, c("robo_transportista", "narcomenudeo")))
writeLines(c("% Generado por codigo/informe/30_cifras_tablas_figuras.R — no editar a mano", M), "informe/cifras.tex", useBytes = TRUE)
cat("informe/cifras.tex:", length(M), "cifras\n")

# ---- 9. Cuadros del cuerpo ------------------------------------------------------------------------------------
tab <- function(archivo, lineas) writeLines(c("% Generado por codigo/informe/30_cifras_tablas_figuras.R", lineas), file.path("informe/tablas", archivo), useBytes = TRUE)
fd <- function(x) sprintf("%.3f", x)
lin <- c("\\begin{tabular}{@{}lrrrrr@{}}\\toprule",
         " & Tratados & Vecinos & No vecinos & \\multicolumn{2}{c}{Dif. estandarizada}\\\\\\cmidrule(lr){5-6}",
         "Tasa mensual por 100 mil & media (DE) & media (DE) & media (DE) & vs.\\ vecinos & vs.\\ no vecinos\\\\\\midrule")
for (v in c(VARS, "pob")) {
  z <- DS[variable == (if (v == "pob") "pob" else paste0("t_", v))]; stopifnot(nrow(z) == 1)
  fm <- if (v == "pob") mil else fd
  if (v == "pob") lin <- c(lin, "\\midrule")
  lin <- c(lin, sprintf("%s & %s (%s) & %s (%s) & %s (%s) & %s & %s\\\\", if (v == "pob") "Población (habitantes)" else nom[[v]],
                        fm(z$media_ducto), fm(z$de_ducto), fm(z$media_vecino), fm(z$de_vecino),
                        fm(z$media_no_vecino_sin_ducto), fm(z$de_no_vecino_sin_ducto), f3(z$dif_est_vecino), f3(z$dif_est_no_vecino)))
}
lin <- c(lin, sprintf("Municipios & %s & %s & %s & & \\\\", pobT$n_mun_ducto, pobT$n_mun_vecino, mil(pobT$n_mun_no_vecino_sin_ducto)), "\\bottomrule\\end{tabular}")
tab("descriptivos.tex", lin)

cols <- c("c1_sin_ef", "c2_ef_mun_mes", "c3_principal", "c4_no_vecinos")
lin <- c("\\begin{tabular}{@{}lrrrrrr@{}}\\toprule", " & (1) & (2) & (3) & (4) & \\multicolumn{2}{c}{Columna (3)}\\\\\\cmidrule(lr){6-7}",
         "Delito & & & & & $\\hat\\tau_{DD}/\\sigma$ & MDE$/\\sigma$\\\\\\midrule")
for (v in VARS) {
  z <- SP[resultado == v][match(cols, columna)]; stopifnot(nrow(z) == 4)
  if (v == "homicidios_inegi") lin <- c(lin, "\\midrule")
  lin <- c(lin, sprintf("%s & %s & %s & %s & %s & %s & %s\\\\", nom[[v]], paste0(f3(z$coef[1]), estrella(z$p[1])), paste0(f3(z$coef[2]), estrella(z$p[2])),
                        paste0(f3(z$coef[3]), estrella(z$p[3])), paste0(f3(z$coef[4]), estrella(z$p[4])), f3(z$coef_en_de[3]), f3(z$mde_en_de[3])),
           sprintf(" & (%s) & (%s) & (%s) & (%s) & & \\\\[1pt]", f3(z$ee[1]), f3(z$ee[2]), f3(z$ee[3]), f3(z$ee[4])))
}
z <- SP[resultado == "extorsion"][match(cols, columna)]
lin <- c(lin, "\\midrule", "Intercepto $\\hat\\beta_0$ & sí & absorbido & absorbido & absorbido & & \\\\",
  "EF de municipio & no & sí & sí & sí & & \\\\", "EF de año-mes & no & sí & --- & --- & & \\\\",
  "EF de entidad $\\times$ año-mes & no & no & sí & sí & & \\\\", "Control & vecinos & vecinos & vecinos & no vecinos & & \\\\",
  sprintf("$N$ (SESNSP) & %s & %s & %s & %s & & \\\\", mil(z$n[1]), mil(z$n[2]), mil(z$n[3]), mil(z$n[4])),
  sprintf("Municipios (clusters) & %s & %s & %s & %s & & \\\\", z$municipios[1], z$municipios[2], z$municipios[3], mil(z$municipios[4])),
  "\\bottomrule\\end{tabular}")
tab("progresivas.tex", lin)

esp <- c(principal = "Principal (vecinos)", rob_excluye_2020T2_2021T2 = "Sin 2020-04 a 2021-06", rob_incluye_TAR = "Con municipios TAR",
         placebo_ductos_gas = "Placebo: ductos de gas", placebo_fecha_2017 = "Placebo: fecha 2017-01")
lin <- c("\\begin{tabular}{@{}lrrrrrr@{}}\\toprule", "Especificación & Extorsión & Robo transp. & Secuestro & Narcomen. & Hom. doloso & Hom. INEGI\\\\\\midrule")
for (e in names(esp)) {
  z <- R[especificacion == e][match(VARS, resultado)]; stopifnot(nrow(z) == 6, !anyNA(z$coef))
  lin <- c(lin, paste0(esp[[e]], " & ", paste(sprintf("%s (%s)%s", f3(z$coef), f3(z$p), estrella(z$p)), collapse = " & "), "\\\\"))
}
tab("robusteces.tex", c(lin, "\\bottomrule\\end{tabular}"))

# ---- 10. Cuadros del apéndice ---------------------------------------------------------------------------------
lin <- c("\\begin{tabular}{@{}lrrrrrrr@{}}\\toprule",
         " & & \\multicolumn{3}{c}{Control: vecinos} & \\multicolumn{3}{c}{Control: no vecinos}\\\\\\cmidrule(lr){3-5}\\cmidrule(lr){6-8}",
         "Delito & Media previa & $\\hat\\tau_{DD}$ (EE) & $p$ & $p$ previos & $\\hat\\tau_{DD}$ (EE) & $p$ & $p$ previos\\\\\\midrule")
for (v in VARS) {
  a <- rob("principal", v); b <- rob("rob_control_no_vecinos", v); stopifnot(nrow(a) == 1, nrow(b) == 1)
  if (v == "homicidios_inegi") lin <- c(lin, "\\midrule")
  lin <- c(lin, sprintf("%s & %s & %s (%s) & %s & %s & %s (%s) & %s & %s\\\\", nom[[v]], fd(a$media_previa_tratados), f4(a$coef), f4(a$ee), f3(a$p),
    f3(PJv[resultado == v, p_conjunta_previos]), f4(b$coef), f4(b$ee), f3(b$p), f3(PJn[resultado == v, p_conjunta_previos])))
}
tab("apendice_dos_controles.tex", c(lin, "\\bottomrule\\end{tabular}"))

lin <- c("\\begin{tabular}{@{}lrrrrrrr@{}}\\toprule",
         "Delito & Media previa & $\\hat\\tau_{DD}$ (EE) & $p$ & $p$ previos & Con tercil $\\times$ mes & $p$ & Dif.\\ est.\\ previa\\\\\\midrule")
for (v in VARS) {
  a <- Dc[resultado == v]; t <- Tc[resultado == v]
  if (v == "homicidios_inegi") lin <- c(lin, "\\midrule")
  lin <- c(lin, sprintf("%s & %s & %s (%s) & %s & %s & %s & %s & %s\\\\", nom[[v]], fd(a$media_previa_vecinos), f4(a$coef), f4(a$ee), f3(a$p),
    f3(PJc[resultado == v, p_conjunta_previos]), f4(t$coef), f3(t$p), f3(Bc[variable == v, dif_estandarizada])))
}
lin <- c(lin, "\\midrule", sprintf("Población & %s & & & & & & %s\\\\", mil(Bc[variable == "pob", media_vecinos]), f3(Bc[variable == "pob", dif_estandarizada])))
tab("apendice_desbordamiento.tex", c(lin, "\\bottomrule\\end{tabular}"))

lin <- c("\\begin{tabular}{@{}rlrrrrrr@{}}\\toprule",
         "Col. & Resultado & $\\hat\\tau$ propio & EE propio & Publicado & EE publicado & $p$ previos propio & $p$ previos publicado\\\\\\midrule")
for (i in 1:9) { a <- T2[col == i]; b <- F5p[panel == letters[i]]
  lin <- c(lin, sprintf("%d & %s & %s & %s & %s & %s & %s & %s\\\\", i, a$etiqueta, f4(a$coef), f4(a$ee), f3(a$coef_pub), f3(a$ee_pub), f3(b$p_rango), f3(b$p_pub))) }
tab("apendice_replicacion.tex", c(lin, "\\bottomrule\\end{tabular}"))

FU <- fread("datos/fuentes.csv", colClasses = "character", encoding = "UTF-8")
url <- function(u) paste0("\\url{", gsub("([%#])", "\\\\\\1", u), "}")
txt <- function(u) paste0("\\nolinkurl{", gsub("([%#])", "\\\\\\1", u), "}")
lin <- c("\\begin{longtable}{@{}>{\\raggedright\\arraybackslash}p{5.1cm}>{\\raggedright\\arraybackslash}p{8.4cm}>{\\raggedright\\arraybackslash}p{3.1cm}@{}}",
         "\\caption{Archivos crudos: página oficial (enlace), archivo directo, huella SHA-256 (primeros 12 caracteres) y licencia}\\label{tab:fuentes}\\\\\\toprule",
         "Archivo (\\texttt{datos/crudos/}) & Página oficial y archivo directo & SHA-256 (inicio) y licencia\\\\\\midrule\\endfirsthead",
         "\\caption[]{Archivos crudos (continúa)}\\\\\\toprule",
         "Archivo (\\texttt{datos/crudos/}) & Página oficial y archivo directo & SHA-256 (inicio) y licencia\\\\\\midrule\\endhead")
for (i in seq_len(nrow(FU))) lin <- c(lin, sprintf("\\path{%s} & Página: %s\\newline Archivo: %s & \\texttt{%s}; %s\\\\", FU$archivo[i], url(FU$pagina_oficial[i]),
                                                   txt(FU$url_oficial[i]), substr(FU$sha256[i], 1, 12), FU$licencia[i]))
tab("apendice_fuentes.tex", c(lin, "\\bottomrule\\end{longtable}"))

# ---- 11. Figuras ----------------------------------------------------------------------------------------------
COL <- c(naranja = "#F26430", turquesa = "#0B9A94", tinta = "#16173A")
arma <- function(E, v) { z <- rbind(E[resultado == v, .(trimestre, coef, ee)], data.table(trimestre = "2018T4", coef = 0, ee = 0)); z[order(trimestre)] }
panel_es <- function(a, b, ca, cb, pa, pb, titulo, sub) {
  stopifnot(identical(a$trimestre, b$trimestre)); x <- seq_len(nrow(a)); r <- which(a$trimestre == "2018T4")
  plot(NA, xlim = c(0.5, max(x) + 0.5), ylim = range(c(a$coef, b$coef) - 1.96 * c(a$ee, b$ee), c(a$coef, b$coef) + 1.96 * c(a$ee, b$ee)),
       xaxt = "n", xlab = "", ylab = "Tasa por 100 mil"); title(main = titulo, font.main = 1, line = 1.5)
  rect(r + 0.5, par("usr")[3], max(x) + 1, par("usr")[4], col = adjustcolor("grey60", 0.12), border = NA)
  abline(h = 0, col = "grey55"); abline(v = r, lty = 3, col = "grey35")
  segments(x - 0.17, a$coef - 1.96 * a$ee, x - 0.17, a$coef + 1.96 * a$ee, col = ca, lwd = 0.9); points(x - 0.17, a$coef, pch = pa, cex = 0.5, col = ca)
  segments(x + 0.17, b$coef - 1.96 * b$ee, x + 0.17, b$coef + 1.96 * b$ee, col = cb, lwd = 0.9); points(x + 0.17, b$coef, pch = pb, cex = 0.5, col = cb)
  ax <- which(grepl("T1$", a$trimestre)); axis(1, at = ax, labels = substr(a$trimestre[ax], 1, 4), las = 2, cex.axis = 0.85)
  mtext(sub, side = 3, line = 0.15, cex = 0.55)
}
leyenda <- function(col, pch, txt) { par(fig = c(0, 1, 0, 1), oma = c(0, 0, 0, 0), mar = c(0, 0, 0, 0), new = TRUE); plot.new()
  legend("bottom", horiz = TRUE, bty = "n", cex = 0.8, pch = pch, col = col, lwd = 0.9, legend = txt) }

png("informe/fig/es_dos_controles.png", width = 2550, height = 1900, res = 300)
op <- par(mfrow = c(2, 3), mar = c(2.6, 3.4, 3.1, 0.6), mgp = c(2.1, 0.6, 0), cex = 0.72, oma = c(1.3, 0, 0, 0))
for (v in VARS) panel_es(arma(ESv, v), arma(ESn, v), COL[["turquesa"]], COL[["naranja"]], 19, 17, nom[[v]],
  sprintf("p previos: vecinos %.3f; no vecinos %.3f", PJv[resultado == v, p_conjunta_previos], PJn[resultado == v, p_conjunta_previos]))
leyenda(COL[c("turquesa", "naranja")], c(19, 17), c("Tratados contra vecinos (control principal)", "Tratados contra no vecinos (control alternativo)"))
par(op); invisible(dev.off())

vc <- Dc[resultado != "homicidios_inegi" & p < 0.1, resultado]; stopifnot(identical(vc, c("extorsion", "homicidio_doloso")))
png("informe/fig/desbordamiento.png", width = 2550, height = 1000, res = 300)
op <- par(mfrow = c(1, 2), mar = c(2.6, 3.4, 3.1, 0.6), mgp = c(2.1, 0.6, 0), cex = 0.72, oma = c(1.3, 0, 0, 0))
for (v in vc) panel_es(arma(ESn, v), arma(ESc, v), COL[["naranja"]], COL[["tinta"]], 17, 15, nom[[v]],
  sprintf("p previos: tratados %.3f; vecinos %.3f", PJn[resultado == v, p_conjunta_previos], PJc[resultado == v, p_conjunta_previos]))
leyenda(COL[c("naranja", "tinta")], c(17, 15), c("Tratados contra no vecinos", "Vecinos contra no vecinos (desbordamiento)"))
par(op); invisible(dev.off())

tit <- c(a = "Al menos un cártel", b = "Al menos un cártel establecido", c = "Al menos un cártel retador")
png("informe/fig/caso_2006.png", width = 2550, height = 900, res = 300)
op <- par(mfrow = c(1, 3), mar = c(2.6, 3.4, 3.1, 0.6), mgp = c(2.1, 0.6, 0), cex = 0.72)
for (k in c("a", "b", "c")) {
  z <- F5c[panel == k, .(year, coef, li99, ls99)]; z[year == 2006, `:=`(li99 = 0, ls99 = 0)]; z <- z[order(year)]; stopifnot(nrow(z) == 11)
  plot(NA, xlim = c(1999.5, 2010.5), ylim = range(z$li99, z$ls99), xlab = "", ylab = "Prob. de presencia", xaxt = "n")
  title(main = tit[[k]], font.main = 1, line = 1.5)
  rect(2006.5, par("usr")[3], 2011, par("usr")[4], col = adjustcolor("grey60", 0.12), border = NA)
  abline(h = 0, col = "grey55"); abline(v = 2006, lty = 3, col = "grey35")
  segments(z$year, z$li99, z$year, z$ls99, col = COL[["naranja"]], lwd = 1.1); points(z$year, z$coef, pch = 19, cex = 0.6, col = COL[["naranja"]])
  axis(1, at = 2000:2010, labels = 2000:2010, las = 2, cex.axis = 0.85)
  mtext(sprintf("p previos = %.3f", F5p[panel == k, p_rango]), side = 3, line = 0.15, cex = 0.62)
}
par(op); invisible(dev.off())
cat("Cuadros en informe/tablas/ y figuras en informe/fig/\n")
