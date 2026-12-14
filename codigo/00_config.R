# =============================================================================
# 00_config.R: rutas, paquetes y parámetros
# Estudio: inflación por tipo de hogar en España, 2021-2025
# Datos: INE, Encuesta de Presupuestos Familiares 2024 (cesta de cada hogar) e
#        Índice de Precios de Consumo, medias anuales por subclase (ECOICOP ver.2)
# Los scripts se ejecutan desde la carpeta codigo/
# =============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(jsonlite)
  library(ggplot2)
  library(sandwich)
  library(lmtest)
  library(quantreg)
})

# Rutas ------------------------------------------------------------------------
if (!exists("ruta_base")) ruta_base <- normalizePath("..", winslash = "/")
ruta_orig    <- file.path(ruta_base, "datos_originales")
ruta_datos   <- file.path(ruta_base, "datos_procesados")
ruta_fig     <- file.path(ruta_base, "resultados", "figuras")
ruta_informe <- file.path(ruta_base, "informe")
ruta_tablas  <- file.path(ruta_informe, "tablas")
for (r in c(ruta_orig, ruta_datos, ruta_fig, ruta_tablas)) dir.create(r, showWarnings = FALSE, recursive = TRUE)

# Parámetros ---------------------------------------------------------------------
anio_cesta  <- 2024          # año de la EPF que da la cesta de cada hogar
anio_inicio <- 2020          # base de los índices: la inflación se mide desde la media de 2020
anios       <- 2020:2025     # medias anuales del IPC que se usan
set.seed(20241)

# Fuentes ------------------------------------------------------------------------
# EPF: microdatos anonimizados del INE (base 2006), un zip por año
url_epf <- function(a) sprintf("https://www.ine.es/ftp/microdatos/epf2006/datos_%d.zip", a)
# IPC: API JSON del INE (Tempus3). Medias anuales, ECOICOP ver.2, base 2025
tablas_ipc <- c(grupos = 76144, subgrupos = 76145, clases = 76146, subclases = 76147)
url_ipc <- function(t) sprintf("https://servicios.ine.es/wstempus/js/ES/DATOS_TABLA/%d?nult=25&tip=M", t)

# Etiquetas ----------------------------------------------------------------------
etiq_grupo <- c(
  "01" = "Alimentos y bebidas no alcohólicas", "02" = "Bebidas alcohólicas y tabaco",
  "03" = "Vestido y calzado", "04" = "Vivienda, agua, electricidad y combustibles",
  "05" = "Muebles y artículos del hogar", "06" = "Sanidad", "07" = "Transporte",
  "08" = "Información y comunicaciones", "09" = "Ocio, deporte y cultura", "10" = "Enseñanza",
  "11" = "Restaurantes y alojamiento", "12" = "Seguros y servicios financieros",
  "13" = "Cuidado personal y otros")

# Componentes para descomponer la inflación (códigos EPF por prefijo)
componente <- function(cod) {
  fcase(startsWith(cod, "01"),   "Alimentos y bebidas",
        startsWith(cod, "045"),  "Electricidad, gas y combustibles",
        startsWith(cod, "0722"), "Carburantes",
        startsWith(cod, "041"),  "Alquiler",
        startsWith(cod, "11"),   "Restaurantes y alojamiento",
        default = "Resto")
}
orden_comp <- c("Alimentos y bebidas", "Electricidad, gas y combustibles", "Carburantes",
                "Alquiler", "Restaurantes y alojamiento", "Resto")

# Tema de los gráficos -------------------------------------------------------------
tema <- theme_minimal(base_size = 10) +
  theme(panel.grid.minor = element_blank(), legend.position = "bottom",
        plot.title = element_text(face = "bold", size = 10), plot.title.position = "plot")
col_principal <- "#1F4E79"
col_sec <- "#C55A11"

guardar_fig <- function(p, nombre, ancho = 16, alto = 9) {
  ggsave(file.path(ruta_fig, paste0(nombre, ".png")), p, width = ancho, height = alto, units = "cm", dpi = 300, bg = "white")
}

# Media ponderada y cuantiles ponderados
wmean <- function(x, w) sum(x * w, na.rm = TRUE) / sum(w[!is.na(x)])
wquant <- function(x, w, p) {
  o <- order(x); x <- x[o]; w <- w[o]; cw <- cumsum(w) / sum(w)
  sapply(p, function(q) x[which(cw >= q)[1]])
}
