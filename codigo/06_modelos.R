# =============================================================================
# 06_modelos.R: modelos estadísticos
#  1. Regresión de la inflación acumulada de cada hogar sobre sus características
#     (mínimos cuadrados ponderados con el factor de elevación, errores robustos HC1).
#     Compara la brecha por quintil de gasto sin controles y con controles.
#  2. Regresión cuantílica (percentiles 10, 50 y 90) con las mismas variables.
#  3. Curvas de Engel (forma de Working-Leser): peso de cada componente en la cesta
#     frente al logaritmo del gasto por unidad de consumo. Elasticidad gasto = 1 + b / w.
# =============================================================================

source("00_config.R")
hog <- readRDS(file.path(ruta_datos, "hogares_inflacion.rds"))
hog <- hog[!is.na(estudios) & !ccaa %in% c("Ceuta", "Melilla")]
hog[, ccaa := droplevels(ccaa)]
hog[, peso := FACTOR / mean(FACTOR)]
hog[, quintil := relevel(quintil, ref = "Q5")]

controles <- "edad + tenencia + densidad + tipo_hogar + calefaccion + fuente + nacido + estudios + ccaa"
f_bruta <- infl_acum ~ quintil
f_comp  <- as.formula(paste("infl_acum ~ quintil +", controles))

ols <- function(f, d = hog) {
  m <- lm(f, data = d, weights = peso)
  ct <- coeftest(m, vcov = vcovHC(m, type = "HC1"))
  list(modelo = m, tabla = data.table(termino = rownames(ct), coef = ct[, 1], se = ct[, 2], p = ct[, 4]),
       r2 = summary(m)$r.squared, n = nobs(m))
}
m1 <- ols(f_bruta); m2 <- ols(f_comp)
cat("Brecha Q1 frente a Q5 (pp): sin controles", round(m1$tabla[termino == "quintilQ1", coef], 2),
    "| con controles", round(m2$tabla[termino == "quintilQ1", coef], 2), "| R2:", round(m1$r2, 3), round(m2$r2, 3), "\n")
print(m2$tabla[!grepl("ccaa|Intercept", termino), .(termino, coef = round(coef, 2), se = round(se, 2), p = signif(p, 2))], nrows = 60)

# Importancia de cada bloque de variables: caída del R2 al quitarlo -----------------------
bloques <- c("quintil", strsplit(controles, " \\+ ")[[1]])
r2_full <- m2$r2
imp <- rbindlist(lapply(bloques, function(b) {
  resto <- setdiff(bloques, b)
  r2 <- summary(lm(as.formula(paste("infl_acum ~", paste(resto, collapse = " + "))), data = hog, weights = peso))$r.squared
  data.table(bloque = b, caida_r2 = r2_full - r2)
}))[order(-caida_r2)]
cat("\nCaída del R2 al quitar cada bloque:\n"); print(imp[, .(bloque, caida_r2 = round(caida_r2, 4))])

# Regresión cuantílica --------------------------------------------------------------------
taus <- c(0.1, 0.5, 0.9)
rq_res <- rbindlist(lapply(taus, function(t) {
  m <- rq(f_comp, tau = t, data = hog, weights = peso)
  s <- summary(m, se = "nid")$coefficients
  data.table(tau = t, termino = rownames(s), coef = s[, 1], se = s[, 2], p = s[, 4])
}))
terminos_clave <- c("quintilQ1", "edad75 o más", "densidadZona poco poblada", "tenenciaAlquiler a precio de mercado",
                    "calefaccionGasóleo de calefacción", "fuentePensión de jubilación")
cat("\nRegresión cuantílica, coeficientes seleccionados:\n")
print(dcast(rq_res[termino %in% terminos_clave], termino ~ tau, value.var = "coef")[, lapply(.SD, function(x) if (is.numeric(x)) round(x, 2) else x)])

# Curvas de Engel ---------------------------------------------------------------------------
hog[, lgasto := log(gasto_eq)]
comp_engel <- c(w_alim = "Alimentos y bebidas", w_energia = "Electricidad, gas y combustibles",
                w_carbur = "Carburantes", w_restaur = "Restaurantes y alojamiento")
engel <- rbindlist(lapply(names(comp_engel), function(w) {
  m <- lm(as.formula(paste(w, "~ lgasto + log(NMIEMB) + edad + densidad + ccaa")), data = hog, weights = peso)
  ct <- coeftest(m, vcov = vcovHC(m, type = "HC1"))["lgasto", ]
  wbar <- wmean(hog[[w]], hog$peso)
  data.table(componente = comp_engel[[w]], b = ct[1], se = ct[2], p = ct[4], peso_medio = wbar,
             elasticidad = 1 + ct[1] / wbar, elasticidad_se = ct[2] / wbar)
}))
cat("\nCurvas de Engel (b: cambio del peso por cada aumento del 100 % en log gasto):\n")
print(engel[, .(componente, b = round(b, 4), se = round(se, 4), peso_medio = round(peso_medio, 3), elasticidad = round(elasticidad, 2))])

# Figura: curvas de Engel con medias por veintil de gasto
hog[, veintil := cut(lgasto, breaks = c(-Inf, wquant(lgasto, peso, seq(0.05, 0.95, 0.05)), Inf), labels = FALSE)]
f8 <- melt(hog[, c(.(lgasto = wmean(lgasto, peso)), lapply(.SD, function(x) 100 * wmean(x, peso))), by = veintil, .SDcols = names(comp_engel)],
           id.vars = c("veintil", "lgasto"), variable.name = "comp", value.name = "w")
f8[, comp := factor(comp_engel[as.character(comp)], levels = comp_engel)]
p <- ggplot(f8, aes(exp(lgasto), w, colour = comp)) + geom_point(size = 1.4) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, linewidth = 0.6) +
  scale_x_log10(labels = function(x) format(x, big.mark = ".", decimal.mark = ",", scientific = FALSE)) +
  scale_colour_manual(values = c("#1F4E79", "#C55A11", "#7F7F7F", "#4BACC6"), name = NULL) + guides(colour = guide_legend(nrow = 2)) +
  labs(x = "Gasto monetario anual por unidad de consumo (euros, escala logarítmica)", y = "% del gasto monetario",
       title = "Curvas de Engel: peso de cada componente según el nivel de gasto",
       caption = "Cada punto es la media de un veintil de gasto. Rectas ajustadas sobre los veintiles.") + tema
guardar_fig(p, "F8_curvas_engel")

saveRDS(list(m1 = m1$tabla, m2 = m2$tabla, r2 = c(m1$r2, m2$r2), n = m2$n, importancia = imp, rq = rq_res, engel = engel),
        file.path(ruta_datos, "modelos.rds"))
