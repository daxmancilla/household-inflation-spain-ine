# =============================================================================
# 08_tablas_latex.R: tablas del informe (informe/tablas) y cifras citadas en el texto
# =============================================================================

source("00_config.R")
ipc  <- readRDS(file.path(ruta_datos, "ipc_medias_anuales.rds"))
hog  <- readRDS(file.path(ruta_datos, "hogares_inflacion.rds"))
val  <- readRDS(file.path(ruta_datos, "validacion.rds"))
des  <- readRDS(file.path(ruta_datos, "descriptivos.rds"))
mod  <- readRDS(file.path(ruta_datos, "modelos.rds"))
rob  <- readRDS(file.path(ruta_datos, "robustez.rds"))
corr <- readRDS(file.path(ruta_datos, "correspondencia.rds"))
dir_tab <- file.path(ruta_base, "informe", "tablas"); dir.create(dir_tab, recursive = TRUE, showWarnings = FALSE)

f <- function(x, d = 1) ifelse(is.na(x), "", formatC(round(x, d), format = "f", digits = d, decimal.mark = ",", big.mark = "."))
fs <- function(x, d = 1) ifelse(is.na(x), "", paste0(ifelse(round(x, d) > 0, "+", ifelse(round(x, d) < 0, "$-$", "")), f(abs(x), d)))
est <- function(p) ifelse(p < 0.01, "***", ifelse(p < 0.05, "**", ifelse(p < 0.1, "*", "")))
escribir <- function(lineas, nombre) writeLines(enc2utf8(lineas), file.path(dir_tab, nombre), useBytes = TRUE)

# T1: validación frente al IPC oficial ------------------------------------------------
t1 <- val[, sprintf("%s & %s & %s & %s \\\\", periodo, f(ipc_oficial, 2), f(plutocratico, 2), f(democratico, 2))]
t1 <- c(t1[1:5], "\\midrule", t1[6])
escribir(c("\\begin{tabular}{lrrr}", "\\toprule",
           "Periodo & IPC oficial & Agregado plutocrático & Agregado democrático \\\\", "\\midrule", t1,
           "\\bottomrule", "\\end{tabular}"), "T1_validacion.tex")

# T2: variación de precios de los componentes que explican las diferencias -------------
cods <- c("00", "01", "0115", "0114", "0451", "04521", "04522", "0453", "0722", "0411", "111")
pc <- ipc[codigo %in% cods, .(acum = 100 * (indice[anio == 2025] / indice[anio == 2020] - 1),
                              i22 = 100 * (indice[anio == 2022] / indice[anio == 2021] - 1)), by = .(codigo, nombre)]
pc <- pc[match(cods, codigo)]
pc[codigo == "0453", nombre := "Combustibles líquidos (gasóleo de calefacción)"]
pc[codigo == "0722", nombre := "Carburantes y lubricantes"]
escribir(c("\\begin{tabular}{lrr}", "\\toprule", "Componente del IPC & 2022 & 2021-2025 \\\\", "\\midrule",
           pc[, sprintf("%s & %s & %s \\\\", nombre, f(i22), f(acum))], "\\bottomrule", "\\end{tabular}"), "T2_precios.tex")

# T3: inflación por características del hogar --------------------------------------------
tg <- des$tab_grupos
sel <- c(quintil = "Quintil de gasto equivalente", edad = "Edad de la persona de referencia",
         tenencia = "Tenencia de la vivienda", densidad = "Grado de urbanización",
         fuente = "Fuente principal de ingresos", calefaccion = "Calefacción")
t3 <- c()
for (v in names(sel)) {
  t3 <- c(t3, sprintf("\\multicolumn{6}{l}{\\textit{%s}} \\\\", sel[[v]]))
  t3 <- c(t3, tg[variable == v, sprintf("\\quad %s & %s & %s & %s & %s & %s \\\\", categoria, f(pct_hogares), f(100 * w_alim), f(100 * w_energia), f(infl_2022), f(infl_acum))])
}
t3 <- c(t3, "\\midrule", sprintf("Total & 100,0 & %s & %s & %s & %s \\\\", f(100 * des$nac$w_alim), f(100 * des$nac$w_energia), f(des$nac$infl_2022), f(des$nac$infl_acum)))
escribir(c("\\begin{tabular}{lrrrrr}", "\\toprule",
           " & \\% de & \\multicolumn{2}{c}{Peso en la cesta (\\%)} & \\multicolumn{2}{c}{Inflación (\\%)} \\\\",
           "\\cmidrule(lr){3-4}\\cmidrule(lr){5-6}",
           " & hogares & Alimentos & Energía & 2022 & 2021-2025 \\\\", "\\midrule", t3, "\\bottomrule", "\\end{tabular}"), "T3_grupos.tex")

# T4: regresión de la inflación acumulada ---------------------------------------------------
etiq <- c(quintilQ1 = "Quintil 1", quintilQ2 = "Quintil 2", quintilQ3 = "Quintil 3", quintilQ4 = "Quintil 4",
          `edad35 a 49` = "35 a 49 años", `edad50 a 64` = "50 a 64 años", `edad65 a 74` = "65 a 74 años", `edad75 o más` = "75 años o más",
          `tenenciaPropiedad con hipoteca` = "Propiedad con hipoteca", `tenenciaAlquiler a precio de mercado` = "Alquiler a precio de mercado",
          `tenenciaAlquiler reducido o cesión` = "Alquiler reducido o cesión",
          `densidadZona intermedia` = "Zona intermedia", `densidadZona poco poblada` = "Zona poco poblada",
          calefaccionElectricidad = "Calefacción eléctrica", `calefaccionGas licuado (butano o propano)` = "Gas licuado",
          `calefaccionGasóleo de calefacción` = "Gasóleo de calefacción", `calefaccionLeña, carbón u otras` = "Leña, carbón u otras",
          `calefaccionSin calefacción` = "Sin calefacción",
          `fuentePensión de jubilación` = "Pensión de jubilación", `fuenteOtras pensiones y prestaciones` = "Otras pensiones y prestaciones",
          `nacidoNacido en el extranjero` = "Nacido en el extranjero", estudiosSuperior = "Estudios superiores")
fila <- function(t) {
  a <- mod$m1[termino == t]; b <- mod$m2[termino == t]
  c1 <- if (nrow(a)) sprintf("%s%s & (%s)", fs(a$coef, 2), est(a$p), f(a$se, 2)) else " & "
  sprintf("%s & %s & %s%s & (%s) \\\\", etiq[[t]], c1, fs(b$coef, 2), est(b$p), f(b$se, 2))
}
bloque <- function(titulo, ts) c(sprintf("\\multicolumn{5}{l}{\\textit{%s}} \\\\", titulo), paste("\\quad", sapply(ts, fila)))
t4 <- c(bloque("Quintil de gasto (referencia: quintil 5)", grep("^quintil", names(etiq), value = TRUE)),
        bloque("Edad (referencia: menos de 35)", grep("^edad", names(etiq), value = TRUE)),
        bloque("Tenencia (referencia: propiedad sin hipoteca)", grep("^tenencia", names(etiq), value = TRUE)),
        bloque("Urbanización (referencia: zona densa)", grep("^densidad", names(etiq), value = TRUE)),
        bloque("Calefacción (referencia: gas natural)", grep("^calefaccion", names(etiq), value = TRUE)),
        bloque("Otras (referencia: trabajo por cuenta ajena, nacido en España, estudios primarios)",
               c("fuentePensión de jubilación", "fuenteOtras pensiones y prestaciones", "nacidoNacido en el extranjero", "estudiosSuperior")))
escribir(c("\\begin{tabular}{lrrrr}", "\\toprule", " & \\multicolumn{2}{c}{(1) Sin controles} & \\multicolumn{2}{c}{(2) Con controles} \\\\",
           "\\cmidrule(lr){2-3}\\cmidrule(lr){4-5}", " & Coef. & (e.e.) & Coef. & (e.e.) \\\\", "\\midrule", t4, "\\midrule",
           "Tipo de hogar y comunidad autónoma & \\multicolumn{2}{c}{No} & \\multicolumn{2}{c}{Sí} \\\\",
           sprintf("$R^2$ & \\multicolumn{2}{c}{%s} & \\multicolumn{2}{c}{%s} \\\\", f(mod$r2[1], 3), f(mod$r2[2], 3)),
           sprintf("Hogares & \\multicolumn{2}{c}{%s} & \\multicolumn{2}{c}{%s} \\\\", f(mod$n, 0), f(mod$n, 0)),
           "\\bottomrule", "\\end{tabular}"), "T4_regresion.tex")

# T5: regresión cuantílica -----------------------------------------------------------------
tq <- c("quintilQ1", "edad75 o más", "tenenciaAlquiler a precio de mercado", "densidadZona poco poblada", "calefaccionGasóleo de calefacción", "fuentePensión de jubilación")
t5 <- sapply(tq, function(t) {
  r <- mod$rq[termino == t][order(tau)]; b <- mod$m2[termino == t]
  paste0(etiq[[t]], " & ", paste(sprintf("%s%s", fs(r$coef, 2), est(r$p)), collapse = " & "), " & ", fs(b$coef, 2), est(b$p), " \\\\")
})
escribir(c("\\begin{tabular}{lrrrr}", "\\toprule", " & Percentil 10 & Mediana & Percentil 90 & MCP (media) \\\\", "\\midrule", t5,
           "\\bottomrule", "\\end{tabular}"), "T5_cuantilica.tex")

# T6: curvas de Engel ----------------------------------------------------------------------
t6 <- mod$engel[, sprintf("%s & %s & %s%s & (%s) & %s \\\\", componente, f(100 * peso_medio), fs(100 * b, 2), est(p), f(100 * se, 2), f(elasticidad, 2))]
escribir(c("\\begin{tabular}{lrrrr}", "\\toprule", "Componente & Peso medio (\\%) & $\\beta$ (pp) & (e.e.) & Elasticidad gasto \\\\", "\\midrule", t6,
           "\\bottomrule", "\\end{tabular}"), "T6_engel.tex")

# T7: robustez -----------------------------------------------------------------------------
rb <- rob$rob
orden_c <- c("Media de los hogares", "Quintil 1 frente a quintil 5", "75 años o más frente a menos de 35",
             "Zona poco poblada frente a densamente poblada", "Propiedad sin hipoteca frente a alquiler de mercado",
             "Calefacción de gasóleo frente a gas natural")
esp <- c("R0", "R1", "R3", "R2", "R4")
t7 <- sapply(orden_c, function(cc) {
  vals <- sapply(esp, function(e) { x <- rb[espec == e & comparacion == cc]; if (!nrow(x)) "" else if (is.na(x$se)) f(x$dif, 1) else paste0(fs(x$dif, 1), est(2 * pnorm(-abs(x$dif / x$se)))) })
  paste0(cc, " & ", paste(vals, collapse = " & "), " \\\\")
})
escribir(c("\\begin{tabular}{>{\\raggedright\\arraybackslash}p{6cm}rrrrr}", "\\toprule",
           " & (1) & (2) & (3) & (4) & (5) \\\\",
           " & Principal & Lowe & Cesta 2023 & 13 grupos & Ingreso \\\\", "\\midrule", t7[1], "\\midrule", t7[-1],
           "\\bottomrule", "\\end{tabular}"), "T7_robustez.tex")

# Cifras para el texto ------------------------------------------------------------------
cv <- function(v) tg[variable == v[1] & categoria == v[2]]
q1 <- cv(c("quintil", "Q1")); q5 <- cv(c("quintil", "Q5"))
d1 <- cv(c("decil", "1")); d10 <- cv(c("decil", "10"))
m2 <- mod$m2; gt <- function(t) m2[termino == t]
pctl <- wquant(hog$infl_acum, hog$FACTOR, c(0.1, 0.5, 0.9))
ccaa <- tg[variable == "ccaa" & !categoria %in% c("Ceuta", "Melilla")][order(infl_acum)]
pc_acum <- function(c) pc[codigo == c, acum]
cobert <- corr$cobertura
eng <- mod$engel
cifras <- c(
  sprintf("\\newcommand{\\nHogares}{%s}", f(nrow(hog), 0)),
  sprintf("\\newcommand{\\nHogaresPob}{%s}", f(sum(hog$FACTOR) / 1e6, 2)),
  sprintf("\\newcommand{\\nLineas}{%s}", f(nrow(readRDS(file.path(ruta_datos, "cestas.rds"))), 0)),
  sprintf("\\newcommand{\\ipcAcum}{%s}", f(val[.N, ipc_oficial])),
  sprintf("\\newcommand{\\pluAcum}{%s}", f(val[.N, plutocratico])),
  sprintf("\\newcommand{\\demAcum}{%s}", f(val[.N, democratico])),
  sprintf("\\newcommand{\\pdiez}{%s}", f(pctl[1])), sprintf("\\newcommand{\\pmed}{%s}", f(pctl[2])), sprintf("\\newcommand{\\pnoventa}{%s}", f(pctl[3])),
  sprintf("\\newcommand{\\pctSobreTreinta}{%s}", f(des$pct_sobre_30)),
  sprintf("\\newcommand{\\qUnoAcum}{%s}", f(q1$infl_acum)), sprintf("\\newcommand{\\qCincoAcum}{%s}", f(q5$infl_acum)),
  sprintf("\\newcommand{\\qUnoVeintidos}{%s}", f(q1$infl_2022)), sprintf("\\newcommand{\\qCincoVeintidos}{%s}", f(q5$infl_2022)),
  sprintf("\\newcommand{\\dUnoAcum}{%s}", f(d1$infl_acum)), sprintf("\\newcommand{\\dDiezAcum}{%s}", f(d10$infl_acum)),
  sprintf("\\newcommand{\\brechaQ}{%s}", f(des$difs[variable == "quintil", dif], 1)),
  sprintf("\\newcommand{\\brechaQctrl}{%s}", f(gt("quintilQ1")$coef, 1)),
  sprintf("\\newcommand{\\brechaD}{%s}", f(des$difs[variable == "decil", dif], 1)),
  sprintf("\\newcommand{\\qUnoAlim}{%s}", f(100 * q1$w_alim)), sprintf("\\newcommand{\\qCincoAlim}{%s}", f(100 * q5$w_alim)),
  sprintf("\\newcommand{\\qUnoEner}{%s}", f(100 * q1$w_energia)), sprintf("\\newcommand{\\qCincoEner}{%s}", f(100 * q5$w_energia)),
  sprintf("\\newcommand{\\qUnoRest}{%s}", f(100 * q1$w_restaur)), sprintf("\\newcommand{\\qCincoRest}{%s}", f(100 * q5$w_restaur)),
  sprintf("\\newcommand{\\dUnoCalim}{%s}", f(d1$c_alim)), sprintf("\\newcommand{\\dDiezCalim}{%s}", f(d10$c_alim)),
  sprintf("\\newcommand{\\dUnoCener}{%s}", f(d1$c_energia)), sprintf("\\newcommand{\\dDiezCener}{%s}", f(d10$c_energia)),
  sprintf("\\newcommand{\\dUnoCrest}{%s}", f(d1$c_restaur)), sprintf("\\newcommand{\\dDiezCrest}{%s}", f(d10$c_restaur)),
  sprintf("\\newcommand{\\edadMenos}{%s}", f(cv(c("edad", "Menos de 35"))$infl_acum)), sprintf("\\newcommand{\\edadSetentaycinco}{%s}", f(cv(c("edad", "75 o más"))$infl_acum)),
  sprintf("\\newcommand{\\rural}{%s}", f(cv(c("densidad", "Zona poco poblada"))$infl_acum)), sprintf("\\newcommand{\\urbano}{%s}", f(cv(c("densidad", "Zona densamente poblada"))$infl_acum)),
  sprintf("\\newcommand{\\alquilerMercado}{%s}", f(cv(c("tenencia", "Alquiler a precio de mercado"))$infl_acum)),
  sprintf("\\newcommand{\\propSinHip}{%s}", f(cv(c("tenencia", "Propiedad sin hipoteca"))$infl_acum)),
  sprintf("\\newcommand{\\pesoAlquilerMercado}{%s}", f(100 * cv(c("tenencia", "Alquiler a precio de mercado"))$w_alquiler)),
  sprintf("\\newcommand{\\gasoleo}{%s}", f(cv(c("calefaccion", "Gasóleo de calefacción"))$infl_acum)), sprintf("\\newcommand{\\gasNat}{%s}", f(cv(c("calefaccion", "Gas natural"))$infl_acum)),
  sprintf("\\newcommand{\\gasoleoVeintidos}{%s}", f(cv(c("calefaccion", "Gasóleo de calefacción"))$infl_2022)),
  sprintf("\\newcommand{\\pctGasoleo}{%s}", f(cv(c("calefaccion", "Gasóleo de calefacción"))$pct_hogares)),
  sprintf("\\newcommand{\\jubilacion}{%s}", f(cv(c("fuente", "Pensión de jubilación"))$infl_acum)), sprintf("\\newcommand{\\cuentaAjena}{%s}", f(cv(c("fuente", "Trabajo por cuenta ajena"))$infl_acum)),
  sprintf("\\newcommand{\\revalAcum}{%s}", f(des$reval_acum)), sprintf("\\newcommand{\\pensInfl}{%s}", f(des$pens_infl)),
  sprintf("\\newcommand{\\pensPctMayor}{%s}", f(des$pens_pct_mayor)),
  sprintf("\\newcommand{\\cAlquiler}{%s}", f(abs(gt("tenenciaAlquiler a precio de mercado")$coef), 1)),
  sprintf("\\newcommand{\\cGasoleo}{%s}", f(gt("calefaccionGasóleo de calefacción")$coef, 1)),
  sprintf("\\newcommand{\\cRural}{%s}", f(gt("densidadZona poco poblada")$coef, 1)),
  sprintf("\\newcommand{\\cEdad}{%s}", f(gt("edad75 o más")$coef, 1)),
  sprintf("\\newcommand{\\cJubilacion}{%s}", f(gt("fuentePensión de jubilación")$coef, 2)),
  sprintf("\\newcommand{\\cSuperior}{%s}", f(abs(gt("estudiosSuperior")$coef), 1)),
  sprintf("\\newcommand{\\cExtranjero}{%s}", f(abs(gt("nacidoNacido en el extranjero")$coef), 1)),
  sprintf("\\newcommand{\\rdosUno}{%s}", f(mod$r2[1], 3)), sprintf("\\newcommand{\\rdosDos}{%s}", f(mod$r2[2], 3)),
  sprintf("\\newcommand{\\rdosUnoPct}{%s}", f(100 * mod$r2[1], 1)), sprintf("\\newcommand{\\rdosDosPct}{%s}", f(100 * mod$r2[2], 1)),
  sprintf("\\newcommand{\\impTenencia}{%s}", f(100 * mod$importancia[bloque == "tenencia", caida_r2], 1)),
  sprintf("\\newcommand{\\impCalef}{%s}", f(100 * mod$importancia[bloque == "calefaccion", caida_r2], 1)),
  sprintf("\\newcommand{\\impDensidad}{%s}", f(100 * mod$importancia[bloque == "densidad", caida_r2], 1)),
  sprintf("\\newcommand{\\impQuintil}{%s}", f(100 * mod$importancia[bloque == "quintil", caida_r2], 1)),
  sprintf("\\newcommand{\\rqDiez}{%s}", fs(mod$rq[termino == "quintilQ1" & tau == 0.1, coef], 1)),
  sprintf("\\newcommand{\\rqNoventa}{%s}", fs(mod$rq[termino == "quintilQ1" & tau == 0.9, coef], 1)),
  sprintf("\\newcommand{\\elAlim}{%s}", f(eng[componente == "Alimentos y bebidas", elasticidad], 2)),
  sprintf("\\newcommand{\\elEner}{%s}", f(eng[componente == "Electricidad, gas y combustibles", elasticidad], 2)),
  sprintf("\\newcommand{\\elCarb}{%s}", f(eng[componente == "Carburantes", elasticidad], 2)),
  sprintf("\\newcommand{\\elRest}{%s}", f(eng[componente == "Restaurantes y alojamiento", elasticidad], 2)),
  sprintf("\\newcommand{\\bAlim}{%s}", f(abs(100 * eng[componente == "Alimentos y bebidas", b]), 1)),
  sprintf("\\newcommand{\\ccaaMin}{%s}", ccaa[1, categoria]), sprintf("\\newcommand{\\ccaaMinV}{%s}", f(ccaa[1, infl_acum])),
  sprintf("\\newcommand{\\ccaaMax}{%s}", ccaa[.N, categoria]), sprintf("\\newcommand{\\ccaaMaxV}{%s}", f(ccaa[.N, infl_acum])),
  sprintf("\\newcommand{\\pAlim}{%s}", f(pc_acum("01"))), sprintf("\\newcommand{\\pAceite}{%s}", f(pc_acum("0115"))),
  sprintf("\\newcommand{\\pElec}{%s}", f(pc_acum("0451"))), sprintf("\\newcommand{\\pGasNat}{%s}", f(pc_acum("04521"))),
  sprintf("\\newcommand{\\pGasoleoCal}{%s}", f(pc_acum("0453"))), sprintf("\\newcommand{\\pAlquiler}{%s}", f(pc_acum("0411"))),
  sprintf("\\newcommand{\\pRest}{%s}", f(pc_acum("111"))),
  sprintf("\\newcommand{\\cobSub}{%s}", f(cobert[nivel_ipc == "subclase", peso] / 10, 1)),
  sprintf("\\newcommand{\\cobClase}{%s}", f(cobert[nivel_ipc == "clase", peso] / 10, 1)),
  sprintf("\\newcommand{\\robQmin}{%s}", f(min(rb[comparacion == "Quintil 1 frente a quintil 5", dif]), 1)),
  sprintf("\\newcommand{\\robQmax}{%s}", f(max(rb[comparacion == "Quintil 1 frente a quintil 5", dif]), 1)),
  sprintf("\\newcommand{\\robGruposAlq}{%s}", fs(-rb[espec == "R2" & comparacion == "Propiedad sin hipoteca frente a alquiler de mercado", dif], 1)))
escribir(cifras, "cifras.tex")
cat("Tablas escritas en", dir_tab, "\n"); print(list.files(dir_tab))
