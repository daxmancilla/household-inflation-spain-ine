# =============================================================================
# 01_preparar_ipc.R: medias anuales del IPC por grupo, subgrupo, clase y subclase
# Fuente: INE, API Tempus3. Clasificación ECOICOP ver.2 (COICOP 2018), base 2025 = 100.
# El INE reclasificó en 2026 toda la serie con ECOICOP ver.2, de modo que los índices
# de 2020-2025 usan la misma clasificación que la EPF 2024.
# =============================================================================

source("00_config.R")

dir.create(file.path(ruta_orig, "ipc"), showWarnings = FALSE)
archivo_ipc <- function(nivel) file.path(ruta_orig, "ipc", sprintf("ipc_%s_media_anual.json", nivel))
for (n in names(tablas_ipc)) {
  if (!file.exists(archivo_ipc(n))) download.file(url_ipc(tablas_ipc[[n]]), archivo_ipc(n), mode = "wb", quiet = TRUE)
}

leer_tabla <- function(archivo) {
  j <- fromJSON(archivo, simplifyVector = FALSE)
  rbindlist(lapply(j, function(s) {
    md <- s$MetaData
    tipo <- Filter(function(x) x$FK_Variable == 3, md)[[1]]$Nombre
    if (tipo != "Media anual") return(NULL)
    v <- Filter(function(x) !(x$FK_Variable %in% c(349, 3)), md)[[1]]
    data.table(codigo = gsub("\\.", "", v$Codigo), nombre = trimws(v$Nombre),
               anio   = vapply(s$Data, function(d) as.integer(d$Anyo), 1L),
               indice = vapply(s$Data, function(d) if (is.null(d$Valor)) NA_real_ else as.numeric(d$Valor), 1))
  }))
}

ipc <- unique(rbindlist(lapply(names(tablas_ipc), function(n) leer_tabla(archivo_ipc(n)))))
ipc[codigo == "00", nombre := "Índice general"]
ipc[, nivel := fcase(codigo == "00", "general", nchar(codigo) == 2, "grupo", nchar(codigo) == 3, "subgrupo",
                      nchar(codigo) == 4, "clase", nchar(codigo) == 5, "subclase")]
ipc <- ipc[anio %in% anios]

# Una serie solo sirve si tiene índice en todos los años del periodo
completas <- ipc[!is.na(indice), .N, by = codigo][N == length(anios), codigo]
ipc[, completa := codigo %in% completas]

cat("Series del IPC por nivel (completas 2020-2025 / total):\n")
print(ipc[anio == 2025, .(completas = sum(completa), total = .N), by = nivel])

# Comprobación: inflación media anual del índice general
gen <- ipc[codigo == "00"][order(anio)][, inflacion := 100 * (indice / shift(indice) - 1)]
cat("\nInflación anual del índice general (media anual, %):\n"); print(gen[, .(anio, indice, inflacion = round(inflacion, 1))])

saveRDS(ipc, file.path(ruta_datos, "ipc_medias_anuales.rds"))
