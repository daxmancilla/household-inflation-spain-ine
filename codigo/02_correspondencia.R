# =============================================================================
# 02_correspondencia.R: a qué índice del IPC se asocia cada producto de la EPF 2024
#
# La EPF 2024 codifica el gasto con la COICOP 2018 "de recogida" del INE (5 dígitos).
# Las clases (4 dígitos) coinciden con las del IPC, pero el quinto dígito no siempre
# designa el mismo producto: por ejemplo, el 01124 de la EPF es carne de ave y el
# 01.1.2.4 del IPC son despojos. Por eso:
#   1. En las clases que el IPC divide en dos o más subclases, cada producto de la EPF
#      se asigna a su subclase según el nombre (tabla manual de abajo).
#   2. En el resto, y cuando el producto no encaja en una sola subclase, se usa el
#      índice de la clase.
#   3. Si la clase no tiene índice, se sube al subgrupo, al grupo o al índice general.
# =============================================================================

source("00_config.R")

ipc <- readRDS(file.path(ruta_datos, "ipc_medias_anuales.rds"))
series_ok <- unique(ipc[completa == TRUE, codigo])

# Productos de la EPF 2024 y su gasto monetario total (para medir la cobertura) -----
dir_epf <- file.path(ruta_orig, sprintf("epf%d", anio_cesta), "csv")
dr <- fromJSON(file.path(dir_epf, sprintf("dr_EPFgastos_%d.json", anio_cesta)), simplifyVector = FALSE)
epf <- data.table(cod = names(dr$codelists$ECOICOP), nombre_epf = unlist(dr$codelists$ECOICOP))
g <- fread(file.path(dir_epf, sprintf("EPFgastos_%d.tab", anio_cesta)), select = c("CODIGO", "GASTMON"),
           colClasses = list(character = "CODIGO"))
epf <- merge(epf, g[, .(gasto = sum(GASTMON, na.rm = TRUE)), by = .(cod = CODIGO)], by = "cod", all = TRUE)
epf[is.na(gasto), gasto := 0]

# Tabla manual: clase (4 dígitos), quinto dígito en la EPF -> quinto dígito en el IPC.
# "C" significa que el producto no encaja en una sola subclase y se usa la clase.
manual <- fread(text = "
clase,epf,ipc
0111,1,1
0111,2,2
0111,3,3
0111,4,3
0111,5,4
0111,6,5
0111,9,9
0112,1,2
0112,2,2
0112,3,2
0112,4,2
0112,5,2
0112,6,3
0112,7,4
0112,8,C
0112,9,5
0113,1,1
0113,2,1
0113,3,2
0113,4,3
0113,5,4
0113,6,4
0113,7,C
0113,8,6
0114,1,1
0114,2,2
0114,3,3
0114,4,4
0114,5,5
0114,6,6
0114,7,7
0114,8,8
0114,9,C
0115,1,1
0115,2,1
0115,3,C
0115,4,2
0115,9,C
0116,1,2
0116,2,1
0116,3,3
0116,4,3
0116,5,3
0116,6,1
0116,7,4
0116,8,5
0116,9,C
0116,C,9
0116,D,8
0116,E,9
0117,1,1
0117,2,1
0117,3,1
0117,4,2
0117,5,3
0117,6,4
0117,7,5
0117,8,6
0117,9,C
0117,B,8
0117,C,9
0117,D,9
0118,1,1
0118,2,C
0118,3,3
0118,4,C
0118,5,5
0118,6,6
0118,9,9
0119,1,1
0119,2,2
0119,3,3
0119,4,4
0119,9,9
0230,1,1
0230,2,2
0230,9,9
0312,1,1
0312,2,1
0312,3,2
0312,4,2
0312,5,3
0312,6,C
0321,1,1
0321,2,3
0321,3,2
0321,4,3
0321,5,3
0412,1,1
0412,2,1
0412,3,2
0412,4,2
0412,5,2
0412,6,2
0452,1,1
0452,2,1
0452,3,2
0452,4,2
0511,1,1
0511,2,1
0511,3,3
0511,4,4
0521,1,1
0521,2,2
0521,3,3
0521,9,C
0531,1,1
0531,2,1
0531,3,1
0531,4,2
0531,5,3
0531,6,4
0531,9,C
0532,1,1
0532,2,2
0532,9,C
0540,1,1
0540,2,1
0540,3,3
0540,4,C
0552,1,1
0552,2,2
0561,1,1
0561,2,9
0561,9,9
0612,1,C
0612,2,2
0612,3,2
0612,9,3
0613,1,1
0613,2,2
0613,3,C
0613,9,C
0711,1,1
0711,2,2
0721,1,1
0721,2,2
0721,3,3
0722,1,1
0722,2,2
0722,3,C
0722,4,C
0724,1,1
0724,2,1
0724,3,2
0724,4,3
0724,5,3
0724,6,C
0731,1,1
0731,2,1
0731,3,2
0732,1,1
0732,2,1
0732,3,2
0732,4,3
0733,1,1
0733,2,2
0921,1,1
0921,2,2
0921,3,2
0946,1,C
0946,2,2
0946,3,3
0971,1,1
0971,9,9
1010,1,1
1010,2,1
1010,3,2
1111,1,1
1111,2,1
1111,3,1
1111,4,1
1111,5,1
1111,6,2
1120,1,1
1120,2,2
1120,3,1
1120,4,3
1313,1,1
1313,2,2
1330,1,C
1330,2,2
1330,3,3
1330,9,C
", colClasses = "character")
manual[, cod := paste0(clase, epf)]
manual[, cod_ipc_manual := fifelse(ipc == "C", NA_character_, paste0(clase, ipc))]

# Comprobación: toda clase del IPC con 2 o más subclases debe estar en la tabla manual
sub_ipc <- unique(ipc[nivel == "subclase", codigo])
multi <- names(which(table(substr(sub_ipc, 1, 4)) >= 2))
falta <- epf[gasto > 0 & substr(cod, 1, 4) %in% multi & !(cod %in% manual$cod)]
if (nrow(falta)) { print(falta); stop("Productos de clases con varias subclases sin asignar") }
if (any(!manual$cod_ipc_manual %in% c(sub_ipc, NA))) stop("La tabla manual apunta a subclases inexistentes")

# Asignación ----------------------------------------------------------------------
epf <- merge(epf, manual[, .(cod, cod_ipc_manual)], by = "cod", all.x = TRUE)
asignar <- function(cod, manual_cod) {
  cand <- c(manual_cod, substr(cod, 1, 4), substr(cod, 1, 3), substr(cod, 1, 2), "00")
  cand <- cand[!is.na(cand)]
  cand[cand %in% series_ok][1]
}
epf[, cod_ipc := mapply(asignar, cod, cod_ipc_manual)]
epf[, nivel_ipc := fcase(cod_ipc == "00", "general", nchar(cod_ipc) == 2, "grupo", nchar(cod_ipc) == 3, "subgrupo",
                         nchar(cod_ipc) == 4, "clase", nchar(cod_ipc) == 5, "subclase")]
epf <- merge(epf, unique(ipc[, .(cod_ipc = codigo, nombre_ipc = nombre)]), by = "cod_ipc", all.x = TRUE)
epf[, peso := 1000 * gasto / sum(gasto)]

cobertura <- epf[gasto > 0, .(productos = .N, peso = round(sum(peso), 1)), by = nivel_ipc][order(-peso)]
cat("Cobertura de la correspondencia (peso por mil del gasto monetario):\n"); print(cobertura)
cat("\nSubclases del IPC usadas:", epf[nivel_ipc == "subclase", uniqueN(cod_ipc)], "\n")

setcolorder(epf, c("cod", "nombre_epf", "cod_ipc", "nivel_ipc", "nombre_ipc", "peso"))
fwrite(epf[order(cod), .(cod_epf = cod, nombre_epf, cod_ipc, nivel_ipc, nombre_ipc, peso_por_mil = round(peso, 3))],
       file.path(ruta_base, "resultados", "correspondencia_epf2024_ipc.csv"))
saveRDS(list(map = epf, cobertura = cobertura), file.path(ruta_datos, "correspondencia.rds"))
