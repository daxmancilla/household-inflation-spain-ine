# =============================================================================
# 04_inflacion_hogares.R: inflación de cada hogar, 2021-2025
#
# Método principal: índice encadenado con las proporciones de gasto de 2024 de cada
# hogar, como en los estudios del Banco de España y de EsadeEcPol con la EPF. Con s_hi
# la proporción del gasto del hogar h en el producto i y P_it el índice del IPC asociado:
#
#   inflación del año t:      pi_ht = sum_i s_hi * (P_it / P_i,t-1 - 1)
#   índice (2020 = 100):      I_ht  = I_h,t-1 * (1 + pi_ht)
#   inflación acumulada:      I_h,2025 / 100 - 1
#
# Contribución del producto i (suman la inflación acumulada):
#   sum_t I_h,t-1 / 100 * s_hi * (P_it / P_i,t-1 - 1)
#
# Alternativa (robustez): índice de Lowe, el coste de las cantidades de 2024 a los
# precios de cada año: I_ht = 100 * [sum_i s_hi P_it/P_i,2024] / [sum_i s_hi P_i,2020/P_i,2024].
# =============================================================================

source("00_config.R")

ipc <- readRDS(file.path(ruta_datos, "ipc_medias_anuales.rds"))
h   <- readRDS(file.path(ruta_datos, "hogares.rds"))
g   <- readRDS(file.path(ruta_datos, "cestas.rds"))

P <- dcast(ipc[completa == TRUE, .(cod_ipc = codigo, anio, indice)], cod_ipc ~ anio, value.var = "indice")
g <- merge(g, P, by = "cod_ipc", all.x = TRUE)
anos_txt <- as.character(anios)
if (anyNA(g[, ..anos_txt])) stop("Hay productos sin índice en algún año")

# Variación de precio de cada producto en cada año
anos_inf <- anios[-1]
for (a in anos_inf) g[, (paste0("r", a)) := get(as.character(a)) / get(as.character(a - 1)) - 1]

# Inflación anual e índice de cada hogar ------------------------------------------------
hog_inf <- g[, lapply(.SD, function(r) 100 * sum(s * r)), by = NUMERO, .SDcols = paste0("r", anos_inf)]
setnames(hog_inf, paste0("r", anos_inf), paste0("infl_", anos_inf))
hog_inf[, I2020 := 100]
for (a in anos_inf) hog_inf[, (paste0("I", a)) := get(paste0("I", a - 1)) * (1 + get(paste0("infl_", a)) / 100)]
hog_inf[, infl_acum := I2025 - 100]

# Contribuciones por componente a la inflación acumulada
g <- merge(g, hog_inf[, c("NUMERO", paste0("I", anios[-length(anios)])), with = FALSE], by = "NUMERO")
g[, contr := Reduce(`+`, lapply(anos_inf, function(a) get(paste0("I", a - 1)) * s * get(paste0("r", a))))]
contr <- dcast(g[, .(c = sum(contr)), by = .(NUMERO, componente)], NUMERO ~ componente, value.var = "c", fill = 0)
setnames(contr, orden_comp, paste0("c_", c("alim", "energia", "carbur", "alquiler", "restaur", "resto")), skip_absent = TRUE)
hog_inf <- merge(hog_inf, contr, by = "NUMERO")
if (hog_inf[, max(abs(infl_acum - rowSums(.SD))), .SDcols = patterns("^c_")] > 1e-8)
  stop("Las contribuciones no suman la inflación acumulada")

# Alternativa: índice de Lowe con las cantidades de 2024
lowe <- g[, .(num25 = sum(s * `2025` / `2024`), num20 = sum(s * `2020` / `2024`)), by = NUMERO]
lowe[, infl_acum_lowe := 100 * (num25 / num20 - 1)]
hog_inf <- merge(hog_inf, lowe[, .(NUMERO, infl_acum_lowe)], by = "NUMERO")

hog <- merge(h, hog_inf, by = "NUMERO")

# Agregados nacionales frente al IPC oficial ------------------------------------------
# Democrático: cada hogar pesa lo mismo. Plutocrático: cada hogar pesa según su gasto, como en el IPC.
w_dem <- hog$FACTOR; w_plu <- hog$FACTOR * hog$gasto_hogar
gen <- ipc[codigo == "00"][order(anio)]
validacion <- data.table(
  periodo = c(as.character(anos_inf), "Acumulada 2021-2025"),
  ipc_oficial  = c(100 * (gen$indice[-1] / gen$indice[-nrow(gen)] - 1), 100 * (gen[anio == 2025, indice] / gen[anio == 2020, indice] - 1)),
  plutocratico = c(sapply(paste0("infl_", anos_inf), function(v) wmean(hog[[v]], w_plu)), wmean(hog$infl_acum, w_plu)),
  democratico  = c(sapply(paste0("infl_", anos_inf), function(v) wmean(hog[[v]], w_dem)), wmean(hog$infl_acum, w_dem)),
  lowe_plutocratico = c(rep(NA, length(anos_inf)), wmean(hog$infl_acum_lowe, w_plu)))
cat("Inflación media anual y acumulada (%): agregados de la EPF frente al IPC oficial\n")
print(validacion[, lapply(.SD, function(x) if (is.numeric(x)) round(x, 2) else x)])

cat("\nDistribución de la inflación acumulada 2021-2025 entre hogares (pp), percentiles 5, 10, 25, 50, 75, 90, 95:\n")
print(round(wquant(hog$infl_acum, hog$FACTOR, c(0.05, 0.1, 0.25, 0.5, 0.75, 0.9, 0.95)), 1))
cat("Correlación entre hogares del método principal y el índice de Lowe:", round(cor(hog$infl_acum, hog$infl_acum_lowe), 3), "\n")

saveRDS(hog, file.path(ruta_datos, "hogares_inflacion.rds"))
saveRDS(validacion, file.path(ruta_datos, "validacion.rds"))
