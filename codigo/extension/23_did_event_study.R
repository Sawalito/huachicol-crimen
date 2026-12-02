# 23_did_event_study.R — Estimaciones de la extensión con el control de vecinos: DiD principal (ecuación 2 del
# informe), robusteces, placebos y event study trimestral (ecuación 3) con la prueba conjunta de los previos.
source("codigo/comun.R")
out <- "resultados/extension"; dir.create(out, recursive = TRUE, showWarnings = FALSE)

principales <- c("extorsion", "robo_transportista", "secuestro", "narcomenudeo", "homicidio_doloso")
validacion <- "homicidios_inegi"
secundarios <- c("robo_vehiculo", "robo_negocio", "total_fuero_comun")
todos <- c(principales, validacion, secundarios)
P <- lee_panel(todos)

# Grupos (geografía 2010 del paquete de los autores), incluida la variable de ductos de gas del placebo
G <- agrega_gas2(lee_final()[year == 2010])[, .(cvegeo, poliductos, TAR, pip_neighbor_NOTAR, pipgas_neighbor_NOTAR, gas2)]
P <- merge(P, G, by = "cvegeo")
P[, ducto := as.integer(poliductos == 1)]
muestra <- list(
  principal  = P[grupo %in% c("ducto", "vecino")],
  no_vecinos = P[grupo %in% c("ducto", "no_vecino_sin_ducto")],
  con_TAR    = P[st_ne(pip_neighbor_NOTAR, 0)],                                # sin el filtro TAR != 1
  gas        = P[st_ne(pipgas_neighbor_NOTAR, 0) & st_ne(TAR, 1) & !is.na(gas2)])
stopifnot(muestra$principal[ducto == 1, uniqueN(cvegeo)] == 259, muestra$principal[ducto == 0, uniqueN(cvegeo)] == 347)
tam <- rbindlist(lapply(names(muestra), function(k) muestra[[k]][, .(muestra = k, tratados = uniqueN(cvegeo[ducto == 1 | (k == "gas" & gas2 == 1)]),
                                                                      municipios = uniqueN(cvegeo))]))
fwrite(tam, file.path(out, "tamanos_muestra.csv")); print(tam)

did <- function(dt, y) feols(as.formula(paste0(y, " ~ ducto:post | cvegeo + code_state^periodo")), data = dt,
                             cluster = ~cvegeo, ssc = SSC_REGHDFE, fixef.rm = "singleton")
fila <- function(m, esp, resultado, rol, dt, y) {
  ct <- coeftable(m); k <- rownames(ct)[1]
  data.table(especificacion = esp, resultado = resultado, rol = rol, coef = ct[k, 1], ee = ct[k, 2], p = ct[k, 4],
             mde = 2.8 * ct[k, 2], n = nobs(m), municipios = as.integer(fitstat(m, "g")[[1]]),
             media_previa_tratados = dt[ducto == 1 & anio <= 2018, mean(get(y), na.rm = TRUE)])
}
rol_de <- function(v) if (v %in% principales) "principal" else if (v == validacion) "validacion" else "secundario"
R <- list()
# Principal: cinco delitos, validación con el INEGI y resultados secundarios
for (v in todos) { y <- paste0("t_", v); dt <- muestra$principal
  R[[length(R) + 1]] <- fila(did(dt, y), "principal", v, rol_de(v), dt, y) }
# Robusteces y placebos
for (v in c(principales, validacion)) {
  y <- paste0("t_", v)
  dt <- muestra$no_vecinos; R[[length(R) + 1]] <- fila(did(dt, y), "rob_control_no_vecinos", v, rol_de(v), dt, y)
  dt <- muestra$principal[!(periodo >= "2020-04" & periodo <= "2021-06")]
  R[[length(R) + 1]] <- fila(did(dt, y), "rob_excluye_2020T2_2021T2", v, rol_de(v), dt, y)
  dt <- muestra$con_TAR; R[[length(R) + 1]] <- fila(did(dt, y), "rob_incluye_TAR", v, rol_de(v), dt, y)
  dt <- copy(muestra$gas); dt[, ducto := as.integer(gas2 == 1)]
  R[[length(R) + 1]] <- fila(did(dt, y), "placebo_ductos_gas", v, rol_de(v), dt, y)
  dt <- copy(muestra$principal[anio <= 2018]); dt[, post := as.integer(anio >= 2017)]
  R[[length(R) + 1]] <- fila(did(dt, y), "placebo_fecha_2017", v, rol_de(v), dt, y)
}
R <- rbindlist(R)
R[rol == "principal", p_bonferroni := pmin(1, 5 * p)]
fwrite(R, file.path(out, "did_resultados.csv"))

# Event study trimestral, referencia 2018T4, control de vecinos
ES <- list(); PJ <- list()
for (v in c(principales, validacion)) {
  e <- event_study(muestra$principal, paste0("t_", v))
  ES[[v]] <- cbind(resultado = v, e$es); PJ[[v]] <- cbind(resultado = v, e$pj); invisible(gc())
}
fwrite(rbindlist(ES), file.path(out, "event_study_vecinos.csv")); fwrite(rbindlist(PJ), file.path(out, "prueba_previos_vecinos.csv"))
print(R[especificacion == "principal", .(resultado, coef = round(coef, 4), ee = round(ee, 4), p = round(p, 3), n)])
print(rbindlist(PJ))
