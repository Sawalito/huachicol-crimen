# 21_homicidios_inegi.R — Homicidios del INEGI (Estadísticas de Defunciones Registradas, datos abiertos) por
# municipio y mes de ocurrencia, 2015-01 a 2025-12.
# Homicidio = tipo de defunción presunta 2. La variable se llama `presunto` en 2015–2021 y `tipo_defun` en
# 2022–2025 (diccionarios de cada año). Se cuenta por lugar (ent_ocurr, mun_ocurr) y fecha de ocurrencia
# (anio_ocur, mes_ocurr), juntando los 11 años de registro. Cada zip se lee un año a la vez: se extrae el CSV
# a un directorio temporal, se leen 6 columnas y se borra.
source("codigo/comun.R")
out <- "resultados/extension"; dir.create(out, recursive = TRUE, showWarnings = FALSE)

lee_anio <- function(y) {
  zip <- file.path(DIR_INEGI, sprintf("edr_%d_csv.zip", y))
  l <- utils::unzip(zip, list = TRUE)$Name
  l <- l[grepl("^conjunto_de_datos/.*\\.(csv|CSV)$", l) & !grepl("bitacora", l, ignore.case = TRUE)]; stopifnot(length(l) == 1)
  tmp <- tempfile(); on.exit(unlink(tmp, recursive = TRUE))
  utils::unzip(zip, files = l, exdir = tmp); f <- file.path(tmp, l)
  vt <- intersect(c("presunto", "tipo_defun"), names(fread(f, nrows = 0))); stopifnot(length(vt) == 1)
  x <- fread(f, select = c("ent_ocurr", "mun_ocurr", "anio_ocur", "mes_ocurr", "causa_def", vt), colClasses = "character", encoding = "Latin-1")
  setnames(x, vt, "tipo")
  x[, (names(x)) := lapply(.SD, function(v) trimws(gsub("\t", "", v)))]
  x <- x[as.integer(tipo) == 2]; x[, anio_registro := y]
  x
}
H <- rbindlist(lapply(2015:2025, function(y) { z <- lee_anio(y); invisible(gc()); z }))
H[, `:=`(ent = as.integer(ent_ocurr), mun = as.integer(mun_ocurr), anio = as.integer(anio_ocur), mes = as.integer(mes_ocurr))]

# Registros sin fecha, lugar o con ocurrencia antes de 2015, por año de registro
diag <- H[, .(total = .N,
              anio_ocur_antes_2015 = sum(anio < 2015, na.rm = TRUE),
              anio_ocur_desconocido = sum(is.na(anio) | anio == 9999),
              mes_desconocido = sum(is.na(mes) | mes == 99),
              ent_ext_o_desc = sum(is.na(ent) | ent > 32),
              mun_desconocido = sum(is.na(mun) | mun == 999)), by = anio_registro]
fwrite(diag, file.path(out, "inegi_faltantes_homicidios.csv")); print(diag)

V <- H[anio %between% c(2015, 2025) & mes %between% c(1, 12) & ent %between% c(1, 32) & mun != 999 & !is.na(mun)]
V[, cvegeo := cvegeo(ent, mun)]
# Registro tardío: homicidios por mes de ocurrencia y año de registro. Las defunciones de 2025 registradas en
# 2026 todavía no están publicadas, así que los últimos meses de 2025 quedan incompletos.
rez <- V[, .(homicidios = .N), by = .(anio_ocur = anio, mes_ocur = mes, anio_registro)][order(anio_ocur, mes_ocur, anio_registro)]
fwrite(rez, file.path(out, "inegi_rezago_registro.csv"))
# Municipios creados después de 2010: se asignan a su municipio de origen cuando este es único
trat <- fread(file.path(INTER, "tratamiento_extension.csv"), colClasses = c(cvegeo = "character"))
cw <- fread("datos/manuales/crosswalk_municipios.csv", colClasses = "character")
unico <- cw[tipo == "unico", .(cvegeo_nuevo, cvegeo_origen)]
V[unico, on = .(cvegeo = cvegeo_nuevo), cvegeo := i.cvegeo_origen]
fuera <- V[!cvegeo %in% trat$cvegeo, .(homicidios = .N), by = .(cvegeo)]
fwrite(fuera, file.path(out, "inegi_claves_fuera_geografia_2010.csv"))
cat("Homicidios con clave fuera de la geografía 2010 (excluidos):", sum(fuera$homicidios), "\n")
V <- V[cvegeo %in% trat$cvegeo, .(homicidios_inegi = .N), by = .(cvegeo, anio, mes)]
M <- merge(CJ(cvegeo = trat$cvegeo, anio = 2015:2025, mes = 1:12), V, by = c("cvegeo", "anio", "mes"), all.x = TRUE)
M[is.na(homicidios_inegi), homicidios_inegi := 0L]   # registro administrativo: sin defunción registrada = 0
fwrite(M, file.path(INTER, "homicidios_inegi_mun_mes.csv"))
cat("Panel INEGI:", nrow(M), "filas; homicidios asignados:", sum(M$homicidios_inegi), "\n")
