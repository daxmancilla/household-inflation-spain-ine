# =============================================================================
# 07_robustez.R: ¿cambian las brechas entre hogares con otras decisiones de cálculo?
#  R0 Principal: índice encadenado, cesta de 2024, detalle por subclase.
#  R1 Índice de Lowe con las cantidades de 2024.
#  R2 Solo los 13 grupos del IPC (sin detalle por producto).
#  R3 Cesta de la EPF 2023 (códigos ECOICOP v1 llevados a la clasificación nueva con
#     la tabla de correspondencias del INE).
#  R4 Quintiles de ingreso equivalente (punto medio del intervalo de ingresos
#     mensuales del hogar dividido por las unidades de consumo) en lugar de gasto.
# =============================================================================

source("00_config.R")
suppressMessages(library(readxl))

ipc  <- readRDS(file.path(ruta_datos, "ipc_medias_anuales.rds"))
hog  <- readRDS(file.path(ruta_datos, "hogares_inflacion.rds"))
g24  <- readRDS(file.path(ruta_datos, "cestas.rds"))
corr <- readRDS(file.path(ruta_datos, "correspondencia.rds"))$map

P <- dcast(ipc[completa == TRUE, .(cod_ipc = codigo, anio, indice)], cod_ipc ~ anio, value.var = "indice")
anos_inf <- anios[-1]
for (a in anos_inf) P[, (paste0("r", a)) := get(as.character(a)) / get(as.character(a - 1)) - 1]
rcols <- paste0("r", anos_inf)

# Inflación acumulada encadenada a partir de las proporciones s y las variaciones de precio
acumulada <- function(d) {
  x <- d[, lapply(.SD, function(r) sum(s * r)), by = NUMERO, .SDcols = rcols]
  x[, infl_acum := 100 * (Reduce(`*`, lapply(.SD, function(v) 1 + v)) - 1), .SDcols = rcols]
  x[, .(NUMERO, infl_acum)]
}

# R2: cada producto con el índice de su grupo
g_r2 <- merge(copy(g24)[, cod_ipc := substr(CODIGO, 1, 2)], P[, c("cod_ipc", rcols), with = FALSE], by = "cod_ipc")
r2 <- acumulada(g_r2)

# R3: cesta de 2023 -----------------------------------------------------------------
# La tabla del INE da, para cada código COICOP 2018 de recogida, los códigos ECOICOP v1
# a los que corresponde. Se invierte: cada código v1 toma la media de las variaciones de
# precio de los códigos 2018 que le corresponden.
tc <- as.data.table(read_excel(file.path(ruta_orig, "Corresp_COICOP_2018_ECOICOP.xlsx"), col_types = "text"))
setnames(tc, c("c18", "lit", "v1", "coef"))
tc <- tc[!is.na(v1)][, c18 := gsub("\\.", "", c18)]
tc <- tc[, .(v1 = trimws(gsub("parte", "", unlist(strsplit(v1, "\\+"))))), by = c18][, v1 := gsub("[^0-9A-Z]", "", v1)][nchar(v1) == 5]
tc <- merge(tc, corr[, .(c18 = cod, cod_ipc)], by = "c18")
tc <- merge(tc, P[, c("cod_ipc", rcols), with = FALSE], by = "cod_ipc")
rel_v1 <- tc[, lapply(.SD, mean), by = v1, .SDcols = rcols]

d23 <- file.path(ruta_orig, "epf2023", "csv")
h23 <- fread(file.path(d23, "EPFhogar_2023.tab"), select = c("NUMERO", "FACTOR", "UC2", "EDADSP", "DENSIDAD", "REGTEN", "CALEF", "FUENCALE"),
             colClasses = list(character = "NUMERO"))
g23 <- fread(file.path(d23, "EPFgastos_2023.tab"), select = c("NUMERO", "CODIGO", "GASTOMON"), colClasses = list(character = c("NUMERO", "CODIGO")))
g23 <- g23[!is.na(GASTOMON) & GASTOMON > 0]
g23[, s := GASTOMON / sum(GASTOMON), by = NUMERO]
g23 <- merge(g23, rel_v1, by.x = "CODIGO", by.y = "v1", all.x = TRUE)
sin_precio <- g23[is.na(r2021), sum(GASTOMON)] / g23[, sum(GASTOMON)]
# Los códigos sin correspondencia toman la variación de su clase, de su grupo o, en último caso, del IPC general
for (k in c(4, 3, 2)) {
  aux <- g23[!is.na(r2021), lapply(.SD, function(r) sum(r * GASTOMON) / sum(GASTOMON)), by = .(pre = substr(CODIGO, 1, k)), .SDcols = rcols]
  g23[, pre := substr(CODIGO, 1, k)]
  g23 <- merge(g23, aux, by = "pre", all.x = TRUE, suffixes = c("", ".aux"))
  for (rc in rcols) g23[is.na(get(rc)), (rc) := get(paste0(rc, ".aux"))]
  g23[, c("pre", paste0(rcols, ".aux")) := NULL]
}
for (rc in rcols) g23[is.na(get(rc)), (rc) := P[cod_ipc == "00", get(rc)]]
r3 <- acumulada(g23)
h23 <- merge(h23, r3, by = "NUMERO")
tot23 <- g23[, .(gm = sum(GASTOMON)), by = NUMERO]
h23 <- merge(h23, tot23, by = "NUMERO")
h23[, gasto_eq := gm / FACTOR / UC2]
cq <- wquant(h23$gasto_eq, h23$FACTOR, seq(0.2, 0.8, 0.2))
h23[, quintil := factor(paste0("Q", findInterval(gasto_eq, cq, left.open = TRUE) + 1))]
h23[, edad := cut(EDADSP, c(-Inf, 34, 49, 64, 74, Inf), labels = c("Menos de 35", "35 a 49", "50 a 64", "65 a 74", "75 o más"))]
h23[, densidad := factor(DENSIDAD, 1:3, c("Zona densamente poblada", "Zona intermedia", "Zona poco poblada"))]
h23[, tenencia := fcase(REGTEN == 1, "Propiedad sin hipoteca", REGTEN == 2, "Propiedad con hipoteca",
                        REGTEN == 3, "Alquiler a precio de mercado", default = "Alquiler reducido o cesión")]
h23[, calefaccion := fcase(CALEF == 6, "Sin calefacción", FUENCALE == 2, "Gas natural", FUENCALE == 4, "Gasóleo de calefacción", default = "Otra")]

# R4: quintiles de ingreso equivalente
punto_medio <- c(`1` = 250, `2` = 750, `3` = 1250, `4` = 1750, `5` = 2250, `6` = 2750, `7` = 4000, `8` = 6000, `9` = 8000, `10` = 10000)
hog[, ing_eq := punto_medio[as.character(INTERIN)] / UC2]
hi <- hog[!is.na(ing_eq)]
# Con intervalos hay empates: se reparten al azar dentro del intervalo para formar quintiles de igual tamaño
hi[, orden := ing_eq + runif(.N, 0, 1e-6)]
hi[, quintil_ing := cut(cumsum(FACTOR[order(orden)])[rank(orden, ties.method = "first")] / sum(FACTOR), c(0, 0.2, 0.4, 0.6, 0.8, 1.0001),
                        labels = paste0("Q", 1:5))]

# Tabla de brechas -----------------------------------------------------------------
dif <- function(d, v, a, b, y = "infl_acum") {
  x <- d[get(v) %in% c(a, b)]; x[, z := as.integer(get(v) == a)]
  m <- lm(as.formula(paste(y, "~ z")), data = x, weights = FACTOR); se <- sqrt(vcovHC(m, type = "HC1")[2, 2])
  c(dif = unname(coef(m)[2]), se = se)
}
comparaciones <- list(c("quintil", "Q1", "Q5", "Quintil 1 frente a quintil 5"),
                      c("edad", "75 o más", "Menos de 35", "75 años o más frente a menos de 35"),
                      c("densidad", "Zona poco poblada", "Zona densamente poblada", "Zona poco poblada frente a densamente poblada"),
                      c("tenencia", "Propiedad sin hipoteca", "Alquiler a precio de mercado", "Propiedad sin hipoteca frente a alquiler de mercado"),
                      c("calefaccion", "Gasóleo de calefacción", "Gas natural", "Calefacción de gasóleo frente a gas natural"))
hog_r1 <- copy(hog)[, infl_acum := infl_acum_lowe]
hog_r2 <- merge(copy(hog)[, infl_acum := NULL], r2, by = "NUMERO")
especs <- list(R0 = hog, R1 = hog_r1, R2 = hog_r2, R3 = h23)
etiq_esp <- c(R0 = "Principal", R1 = "Índice de Lowe", R2 = "Solo 13 grupos", R3 = "Cesta de 2023", R4 = "Quintiles de ingreso")
rob <- rbindlist(lapply(names(especs), function(e) {
  d <- especs[[e]]
  rbindlist(c(list(data.table(espec = e, comparacion = "Media de los hogares", dif = wmean(d$infl_acum, d$FACTOR), se = NA_real_)),
              lapply(comparaciones, function(cc) { r <- dif(d, cc[1], cc[2], cc[3]); data.table(espec = e, comparacion = cc[4], dif = r[["dif"]], se = r[["se"]]) })))
}))
r4 <- dif(hi, "quintil_ing", "Q1", "Q5")
rob <- rbind(rob, data.table(espec = "R4", comparacion = "Quintil 1 frente a quintil 5", dif = r4[["dif"]], se = r4[["se"]]))
rob[, espec_lab := etiq_esp[espec]]
cat("Gasto de 2023 sin correspondencia directa (tomó la variación de su clase o grupo):", round(100 * sin_precio, 1), "%\n")
print(dcast(rob, comparacion ~ espec_lab, value.var = "dif")[, lapply(.SD, function(x) if (is.numeric(x)) round(x, 2) else x)])

saveRDS(list(rob = rob, sin_precio_2023 = sin_precio, n_ingreso = nrow(hi)), file.path(ruta_datos, "robustez.rds"))
