# 01_descarga_datos.R — Descarga los datos crudos, verifica su SHA-256 y extrae los dos archivos que se leen
# desde dentro de un zip (final.csv del paquete de los autores y la población de CONAPO).
#
# Para cada archivo de datos/fuentes.csv:
#   1. Si ya existe en datos/crudos/ y su SHA-256 coincide, no hace nada.
#   2. Si no, lo baja de la URL oficial y verifica el SHA-256.
#   3. Si la URL oficial falla o entrega otro archivo, lo baja de la copia idéntica publicada como asset del
#      release "datos-v1" de este repositorio (solo SESNSP e INEGI, cuyas licencias permiten redistribuir).
#   4. Si nada coincide, se detiene y dice qué archivo bajar a mano y dónde guardarlo.
# Las bases del INEGI no se descomprimen: el script 21 las lee directo del zip, un año a la vez.
source("codigo/comun.R")
options(timeout = 3600)
F <- fread("datos/fuentes.csv", colClasses = "character")

baja <- function(url, destino) {
  if (!nzchar(url)) return(FALSE)
  tmp <- paste0(destino, ".parcial")
  ok <- tryCatch({ utils::download.file(url, tmp, mode = "wb", quiet = TRUE); TRUE }, error = function(e) FALSE,
                 warning = function(w) FALSE)
  if (ok && file.exists(tmp)) { file.rename(tmp, destino); return(TRUE) }
  unlink(tmp); FALSE
}

for (i in seq_len(nrow(F))) {
  f <- F[i]; destino <- file.path(CRUDOS, f$archivo)
  dir.create(dirname(destino), recursive = TRUE, showWarnings = FALSE)
  if (file.exists(destino) && sha_archivo(destino) == f$sha256) { cat("OK (ya estaba)  ", f$archivo, "\n"); next }
  unlink(destino)
  for (url in c(f$url_oficial, f$url_respaldo)) {
    if (!nzchar(url)) next
    cat("Descargando     ", f$archivo, "\n                 desde", url, "\n")
    if (baja(url, destino) && sha_archivo(destino) == f$sha256) break
    unlink(destino)
  }
  if (!file.exists(destino))
    stop("No se pudo obtener ", f$archivo, " con el SHA-256 esperado (", f$sha256, ").\n",
         "Bájalo a mano desde la página oficial ", f$pagina_oficial, " (archivo directo: ", f$url_oficial, ")",
         if (nzchar(f$url_respaldo)) paste0(" o desde ", f$url_respaldo), "\n",
         "y guárdalo como ", destino)
  cat("OK (descargado) ", f$archivo, "\n")
}

# El md5 del paquete de los autores debe ser el que publica Zenodo.
stopifnot(md5_archivo(ZIP_ZENODO) == "80401e14b5abee34380ff69dd88cc1b1")

# Extracciones puntuales (archivos chicos)
extrae <- function(zip, interno, destino) {
  if (file.exists(destino)) return(invisible())
  dir.create(dirname(destino), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(); utils::unzip(zip, files = interno, exdir = tmp, junkpaths = TRUE)
  file.copy(file.path(tmp, basename(interno)), destino); unlink(tmp, recursive = TRUE)
}
extrae(ZIP_ZENODO, "3-replication-package/Data/Derived/non_proprietary_format/final.csv", FINAL_CSV)
extrae(ZIP_CONAPO, "00_Republica_mexicana/2_Gran_Gedad_00_RM.xlsx", XLSX_CONAPO)
cat("\nDatos crudos completos y verificados.\n")
