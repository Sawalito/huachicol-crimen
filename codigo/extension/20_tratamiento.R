# 20_tratamiento.R — Grupos de tratamiento y control de la extensión, con la misma clasificación del paper
# (geografía municipal de 2010 del paquete de los autores, año 2010 de final.csv).
#   con_TAR: municipio con Terminal de Almacenamiento y Reparto (se excluye)
#   ducto: municipio con ducto de refinados (poliductos = 1) y sin TAR            -> tratados
#   vecino: sin ducto, colinda con un municipio con ducto (pip_neighbor_NOTAR = 1) -> control principal
#   no_vecino_sin_ducto: el resto                                                  -> control alternativo
source("codigo/comun.R")
trat <- lee_final()[year == 2010, .(cvegeo, code_state, poliductos, TAR, pip_neighbor_NOTAR, gasoductos)]
trat[, grupo := fifelse(st_eq(TAR, 1), "con_TAR",
                fifelse(st_eq(poliductos, 1), "ducto",
                fifelse(st_eq(pip_neighbor_NOTAR, 1), "vecino", "no_vecino_sin_ducto")))]
stopifnot(trat[grupo == "ducto", .N] == 259L, trat[grupo == "vecino", .N] == 347L)
fwrite(trat, file.path(INTER, "tratamiento_extension.csv"))
print(trat[, .N, by = grupo])
