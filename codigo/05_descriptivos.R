# =============================================================================
# 05_descriptivos.R: inflación por tipo de hogar, contribuciones, pensiones y figuras
# Las medias por grupo son medias de los hogares ponderadas por el factor de elevación.
# Los intervalos al 95 % usan errores estándar robustos (HC1) de una regresión ponderada
# de la inflación del hogar sobre las categorías del grupo.
# =============================================================================

source("00_config.R")
hog <- readRDS(file.path(ruta_datos, "hogares_inflacion.rds"))

grupos <- c(quintil = "Quintil de gasto equivalente", decil = "Decil de gasto equivalente",
            edad = "Edad de la persona de referencia", tenencia = "Régimen de tenencia de la vivienda",
            densidad = "Grado de urbanización", municipio = "Tamaño del municipio",
            fuente = "Fuente principal de ingresos", tipo_hogar = "Tipo de hogar",
            calefaccion = "Fuente de energía de la calefacción", nacido = "País de nacimiento de la persona de referencia",
            estudios = "Estudios de la persona de referencia", ccaa = "Comunidad autónoma")

media_ic <- function(v, y = "infl_acum") {
  d <- hog[!is.na(get(v))]
  f <- lm(as.formula(paste(y, "~ 0 +", v)), data = d, weights = FACTOR)
  se <- sqrt(diag(vcovHC(f, type = "HC1")))
  data.table(variable = v, categoria = levels(droplevels(d[[v]])), media = coef(f), se = se)
}

resumen_grupo <- function(v) {
  d <- hog[!is.na(get(v))]
  r <- d[, c(.(hogares_muestra = .N, pct_hogares = 100 * sum(FACTOR) / sum(hog$FACTOR)),
             lapply(.SD, function(x) wmean(x, FACTOR))),
         by = v, .SDcols = c("infl_acum", paste0("infl_", 2021:2025), grep("^c_|^w_", names(d), value = TRUE))]
  setnames(r, v, "categoria"); r[, categoria := as.character(categoria)]
  r <- merge(r, media_ic(v)[, .(categoria, se)], by = "categoria")
  r[, `:=`(variable = v, orden = match(categoria, levels(d[[v]])))][order(orden)]
}
tab_grupos <- rbindlist(lapply(names(grupos), resumen_grupo), fill = TRUE)

nac <- hog[, c(.(categoria = "Total", hogares_muestra = .N, pct_hogares = 100),
               lapply(.SD, function(x) wmean(x, FACTOR))),
           .SDcols = c("infl_acum", paste0("infl_", 2021:2025), grep("^c_|^w_", names(hog), value = TRUE))]
cat("Total de hogares: inflación acumulada media", round(nac$infl_acum, 2), "pp\n")
print(tab_grupos[variable %in% c("quintil", "edad", "tenencia", "densidad", "fuente", "calefaccion"),
                 .(variable, categoria, n = hogares_muestra, acum = round(infl_acum, 1), se = round(se, 2),
                   i22 = round(infl_2022, 1), i25 = round(infl_2025, 1))], nrows = 100)

# Diferencias entre grupos extremos con su error estándar -------------------------------
dif <- function(v, a, b) {
  d <- hog[get(v) %in% c(a, b)]; d[, x := as.integer(get(v) == a)]
  f <- lm(infl_acum ~ x, data = d, weights = FACTOR); se <- sqrt(vcovHC(f, type = "HC1")[2, 2])
  data.table(variable = v, a = a, b = b, dif = coef(f)[2], se = se, p = 2 * pnorm(-abs(coef(f)[2] / se)))
}
difs <- rbind(dif("quintil", "Q1", "Q5"), dif("decil", "1", "10"), dif("edad", "75 o más", "Menos de 35"),
              dif("densidad", "Zona poco poblada", "Zona densamente poblada"),
              dif("tenencia", "Alquiler a precio de mercado", "Propiedad sin hipoteca"),
              dif("calefaccion", "Gasóleo de calefacción", "Gas natural"),
              dif("fuente", "Pensión de jubilación", "Trabajo por cuenta ajena"))
cat("\nDiferencias de inflación acumulada entre grupos (pp):\n"); print(difs[, .(variable, a, b, dif = round(dif, 2), se = round(se, 2), p = signif(p, 2))])

# Brecha por año entre quintiles 1 y 5
brecha_anual <- tab_grupos[variable == "quintil" & categoria %in% c("Q1", "Q5"),
                           c("categoria", paste0("infl_", 2021:2025)), with = FALSE]

# Dispersión dentro de cada quintil
disp <- hog[, .(p10 = wquant(infl_acum, FACTOR, 0.1), p50 = wquant(infl_acum, FACTOR, 0.5),
                p90 = wquant(infl_acum, FACTOR, 0.9)), by = quintil][order(quintil)]
pct_sobre_30 <- 100 * hog[infl_acum > 30, sum(FACTOR)] / sum(hog$FACTOR)
pct_bajo_ipc <- 100 * hog[infl_acum < 22.08, sum(FACTOR)] / sum(hog$FACTOR)

# Pensiones: revalorización general de las pensiones contributivas ----------------------
# 2021: 0,9 % (Ley 11/2020) y 1,6 % de desviación pagada en enero de 2022 y consolidada;
# 2022: 2,5 % (Ley 22/2021); 2023: 8,5 % (RD 1058/2022); 2024: 3,8 % (RDL 8/2023);
# 2025: 2,8 % (RDL 1/2025 y RD 35/2025). Fuente: Seguridad Social.
reval <- c(`2021` = (1.009 * 1.016 - 1) * 100, `2022` = 2.5, `2023` = 8.5, `2024` = 3.8, `2025` = 2.8)
reval_acum <- 100 * (prod(1 + reval / 100) - 1)
pens <- hog[fuente == "Pensión de jubilación"]
pens_infl <- wmean(pens$infl_acum, pens$FACTOR)
pens_pct_mayor <- 100 * pens[infl_acum > reval_acum, sum(FACTOR)] / sum(pens$FACTOR)
pens_anual <- sapply(2021:2025, function(a) wmean(pens[[paste0("infl_", a)]], pens$FACTOR))
cat("\nPensiones contributivas: revalorización acumulada", round(reval_acum, 1), "% | inflación media de los hogares cuya fuente principal es la jubilación",
    round(pens_infl, 1), "% | hogares de pensionistas con inflación mayor que la revalorización:", round(pens_pct_mayor, 1), "%\n")

saveRDS(list(tab_grupos = tab_grupos, nac = nac, difs = difs, brecha_anual = brecha_anual, disp = disp,
             pct_sobre_30 = pct_sobre_30, pct_bajo_ipc = pct_bajo_ipc, reval = reval, reval_acum = reval_acum,
             pens_infl = pens_infl, pens_pct_mayor = pens_pct_mayor, pens_anual = pens_anual, grupos = grupos),
        file.path(ruta_datos, "descriptivos.rds"))

# Figuras ------------------------------------------------------------------------------
pal_comp <- c("Alimentos y bebidas" = "#1F4E79", "Electricidad, gas y combustibles" = "#C55A11", "Carburantes" = "#7F7F7F",
              "Alquiler" = "#8064A2", "Restaurantes y alojamiento" = "#4BACC6", "Resto" = "#C9C9C9")

# F1: inflación anual por quintil
f1 <- melt(tab_grupos[variable == "quintil", c("categoria", paste0("infl_", 2021:2025)), with = FALSE],
           id.vars = "categoria", variable.name = "anio", value.name = "infl")
f1[, anio := as.integer(sub("infl_", "", anio))]
p <- ggplot(f1, aes(anio, infl, colour = categoria)) + geom_line(linewidth = 0.8) + geom_point(size = 1.6) +
  scale_colour_manual(values = c(Q1 = col_sec, Q2 = "#E2A47C", Q3 = "#A6A6A6", Q4 = "#8FAADC", Q5 = col_principal), name = "Quintil de gasto") +
  labs(x = NULL, y = "Inflación media anual (%)", title = "Inflación anual por quintil de gasto equivalente, 2021-2025") + tema
guardar_fig(p, "F1_inflacion_anual_quintil")

# F2: inflación acumulada por decil y contribución de cada componente
f2 <- melt(tab_grupos[variable == "decil", c("categoria", grep("^c_", names(tab_grupos), value = TRUE)), with = FALSE],
           id.vars = "categoria", variable.name = "comp", value.name = "pp")
f2[, comp := factor(orden_comp[match(comp, paste0("c_", c("alim", "energia", "carbur", "alquiler", "restaur", "resto")))], levels = rev(orden_comp))]
f2[, categoria := factor(categoria, levels = 1:10)]
tot2 <- tab_grupos[variable == "decil", .(categoria = factor(categoria, levels = 1:10), infl_acum)]
p <- ggplot(f2, aes(categoria, pp, fill = comp)) + geom_col(width = 0.75) +
  geom_text(data = tot2, aes(categoria, infl_acum, label = format(round(infl_acum, 1), decimal.mark = ",")), inherit.aes = FALSE, vjust = -0.4, size = 2.8) +
  scale_fill_manual(values = pal_comp, name = NULL, breaks = orden_comp) + guides(fill = guide_legend(nrow = 2)) +
  labs(x = "Decil de gasto equivalente (1 = menor gasto)", y = "Puntos porcentuales", title = "Inflación acumulada 2021-2025 por decil y contribución de cada componente") + tema
guardar_fig(p, "F2_acumulada_decil_contribuciones", alto = 10)

# F3: peso de cada componente en la cesta por decil
f3 <- melt(tab_grupos[variable == "decil", c("categoria", grep("^w_", names(tab_grupos), value = TRUE)), with = FALSE],
           id.vars = "categoria", variable.name = "comp", value.name = "w")
f3[, comp := factor(orden_comp[match(comp, paste0("w_", c("alim", "energia", "carbur", "alquiler", "restaur", "resto")))], levels = orden_comp)]
f3 <- f3[comp != "Resto"][, categoria := as.integer(categoria)]
p <- ggplot(f3, aes(categoria, 100 * w, colour = comp)) + geom_line(linewidth = 0.8) + geom_point(size = 1.4) +
  scale_colour_manual(values = pal_comp, name = NULL) + scale_x_continuous(breaks = 1:10) + guides(colour = guide_legend(nrow = 2)) +
  labs(x = "Decil de gasto equivalente", y = "% del gasto monetario", title = "Peso de cada componente en la cesta de 2024 por decil") + tema
guardar_fig(p, "F3_pesos_cesta_decil")

# F4: inflación acumulada por características del hogar, con intervalo al 95 %
sel <- c("edad", "tenencia", "densidad", "fuente", "calefaccion")
f4 <- tab_grupos[variable %in% sel]
f4[, panel := factor(grupos[variable], levels = grupos[sel])]
f4[, categoria := factor(categoria, levels = rev(unique(categoria)))]
p <- ggplot(f4, aes(infl_acum, categoria)) + geom_vline(xintercept = nac$infl_acum, linetype = "dashed", colour = "grey50") +
  geom_errorbar(aes(xmin = infl_acum - 1.96 * se, xmax = infl_acum + 1.96 * se), width = 0.25, orientation = "y", colour = "grey40") +
  geom_point(colour = col_principal, size = 2) + facet_grid(panel ~ ., scales = "free_y", space = "free_y", labeller = label_wrap_gen(18)) +
  labs(x = "Inflación acumulada 2021-2025 (pp)", y = NULL, title = "Inflación acumulada por características del hogar",
       caption = "La línea discontinua es la media de todos los hogares. Intervalos de confianza al 95 %.") +
  tema + theme(strip.text.y = element_text(angle = 0, hjust = 0, size = 8))
guardar_fig(p, "F4_acumulada_caracteristicas", alto = 17)

# F5: distribución de la inflación acumulada entre hogares
p <- ggplot(hog, aes(infl_acum, weight = FACTOR / sum(FACTOR))) +
  geom_histogram(binwidth = 1, fill = col_principal, colour = "white", boundary = 0) +
  geom_vline(xintercept = 22.08, colour = col_sec, linewidth = 0.8) +
  annotate("text", x = 22.6, y = Inf, label = "IPC oficial (22,1 %)", hjust = 0, vjust = 1.5, size = 3, colour = col_sec) +
  coord_cartesian(xlim = c(5, 40)) + scale_y_continuous(labels = function(x) paste0(format(100 * x, decimal.mark = ","), " %")) +
  labs(x = "Inflación acumulada 2021-2025 (pp)", y = "% de hogares", title = "Distribución de la inflación acumulada entre los hogares") + tema
guardar_fig(p, "F5_distribucion")

# F6: hogares de pensionistas frente a la revalorización de las pensiones
ipc_anual <- readRDS(file.path(ruta_datos, "validacion.rds"))$ipc_oficial[1:5]
f6 <- data.table(anio = 2020:2025,
                 Revalorización = 100 * c(1, cumprod(1 + reval / 100)),
                 `Precios de los hogares de pensionistas` = 100 * c(1, cumprod(1 + pens_anual / 100)),
                 `IPC general` = c(100, 100 * cumprod(1 + ipc_anual / 100)))
f6 <- melt(f6, id.vars = "anio", variable.name = "serie", value.name = "indice")
p <- ggplot(f6, aes(anio, indice, colour = serie, linetype = serie)) + geom_line(linewidth = 0.8) +
  scale_colour_manual(values = c(col_principal, col_sec, "grey50"), name = NULL) +
  scale_linetype_manual(values = c("solid", "solid", "dashed"), name = NULL) +
  labs(x = NULL, y = "Índice (2020 = 100)", title = "Pensión contributiva y precios de los hogares de pensionistas, 2020-2025") + tema
guardar_fig(p, "F6_pensiones")

# F7: comunidades autónomas
f7 <- tab_grupos[variable == "ccaa" & !categoria %in% c("Ceuta", "Melilla")][order(infl_acum)]
f7[, categoria := factor(categoria, levels = categoria)]
p <- ggplot(f7, aes(infl_acum, categoria)) + geom_vline(xintercept = nac$infl_acum, linetype = "dashed", colour = "grey50") +
  geom_errorbar(aes(xmin = infl_acum - 1.96 * se, xmax = infl_acum + 1.96 * se), width = 0.25, orientation = "y", colour = "grey40") +
  geom_point(colour = col_principal, size = 2) +
  labs(x = "Inflación acumulada 2021-2025 (pp)", y = NULL, title = "Inflación acumulada por comunidad autónoma",
       caption = "Precios nacionales; las diferencias solo reflejan la composición de la cesta. Sin Ceuta y Melilla.") + tema
guardar_fig(p, "F7_ccaa", alto = 11)
