# =============================================================================
# 00_descargar_datos.R: descarga los microdatos de la EPF y la tabla de correspondencias
#
# EPF 2024 (cesta principal) y EPF 2023 (prueba de robustez), del servidor de microdatos
# del INE. Cada zip anual contiene un zip por fichero; de cada uno se extraen solo el
# fichero de texto (.tab) y el diseño de registro (.json). Las series del IPC se descargan
# en 01_preparar_ipc.R. Si un fichero ya existe, no se vuelve a descargar.
# =============================================================================

source("00_config.R")
options(timeout = max(1800, getOption("timeout")))

url_corresp <- "https://www.ine.es/ftp/microdatos/epf2006/Corresp_COICOP_2018_ECOICOP.xlsx"

for (a in c(2024, 2023)) {
  dir_a <- file.path(ruta_orig, sprintf("epf%d", a))
  dir_csv <- file.path(dir_a, "csv")
  dir.create(dir_csv, recursive = TRUE, showWarnings = FALSE)
  ficheros <- c("EPFgastos", "EPFhogar", "EPFmhogar")
  if (all(file.exists(file.path(dir_csv, sprintf("%s_%d.tab", ficheros, a))))) next
  zip_a <- file.path(dir_a, sprintf("datos_%d.zip", a))
  if (!file.exists(zip_a)) {
    cat("Descargando", url_epf(a), "\n")
    download.file(url_epf(a), zip_a, mode = "wb", quiet = TRUE)
  }
  tmp <- file.path(tempdir(), sprintf("epf%d", a)); dir.create(tmp, showWarnings = FALSE)
  for (f in ficheros) {
    unzip(zip_a, files = paste0(f, ".zip"), exdir = tmp)
    contenido <- unzip(file.path(tmp, paste0(f, ".zip")), list = TRUE)$Name
    extraer <- grep("^CSV/.*\\.tab$|^dr_.*\\.json$", contenido, value = TRUE)
    unzip(file.path(tmp, paste0(f, ".zip")), files = extraer, exdir = dir_csv, junkpaths = TRUE)
    unlink(file.path(tmp, paste0(f, ".zip")))
  }
  cat("EPF", a, "lista en", dir_csv, "\n")
}

f_corresp <- file.path(ruta_orig, "Corresp_COICOP_2018_ECOICOP.xlsx")
if (!file.exists(f_corresp)) download.file(url_corresp, f_corresp, mode = "wb", quiet = TRUE)
