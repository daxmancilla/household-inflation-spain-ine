# =============================================================================
# 03_preparar_epf.R: hogares de la EPF 2024, sus características y su cesta
#
# La cesta de cada hogar es su gasto monetario por producto (GASTMON). Se excluye el
# gasto no monetario (autoconsumo, salario en especie y alquiler imputado a los
# propietarios), igual que en el IPC, que solo mide precios de compras monetarias.
# Los importes del fichero están elevados a la población; las proporciones de gasto de
# cada hogar no dependen de esa elevación.
# =============================================================================

source("00_config.R")

dir_epf <- file.path(ruta_orig, sprintf("epf%d", anio_cesta), "csv")
if (!file.exists(file.path(dir_epf, sprintf("EPFhogar_%d.tab", anio_cesta))))
  stop("Faltan los microdatos de la EPF ", anio_cesta, ". Descargue ", url_epf(anio_cesta),
       " y extraiga los ficheros CSV (.tab) y los .json de diseño en ", dir_epf)

map <- readRDS(file.path(ruta_datos, "correspondencia.rds"))$map

# Hogares -----------------------------------------------------------------------
vars_h <- c("NUMERO", "FACTOR", "CCAA", "TAMAMU", "DENSIDAD", "NMIEMB", "UC2", "EDADSP", "SEXOSP",
            "PAISNACSP", "ESTUDREDSP", "SITUACTSP", "REGTEN", "TIPHOGAR1", "CALEF", "FUENCALE",
            "FUENPRIN", "INTERIN", "GASTOT", "GASTMON")
h <- fread(file.path(dir_epf, sprintf("EPFhogar_%d.tab", anio_cesta)), select = vars_h,
           colClasses = list(character = "NUMERO"))

ccaa <- c("Andalucía", "Aragón", "Asturias", "Illes Balears", "Canarias", "Cantabria", "Castilla y León",
          "Castilla-La Mancha", "Cataluña", "C. Valenciana", "Extremadura", "Galicia", "C. de Madrid",
          "Región de Murcia", "Navarra", "País Vasco", "La Rioja", "Ceuta", "Melilla")

h[, `:=`(
  gasto_hogar = GASTMON / FACTOR,                      # gasto monetario anual del hogar (euros)
  gasto_eq    = GASTMON / FACTOR / UC2,                # por unidad de consumo (escala OCDE modificada)
  ccaa        = factor(ccaa[as.integer(CCAA)], levels = ccaa),
  edad        = cut(EDADSP, c(0, 34, 49, 64, 74, Inf), labels = c("Menos de 35", "35 a 49", "50 a 64", "65 a 74", "75 o más")),
  tenencia    = factor(fcase(REGTEN == 1, "Propiedad sin hipoteca", REGTEN == 2, "Propiedad con hipoteca",
                             REGTEN == 3, "Alquiler a precio de mercado", REGTEN %in% 4:6, "Alquiler reducido o cesión"),
                       levels = c("Propiedad sin hipoteca", "Propiedad con hipoteca", "Alquiler a precio de mercado", "Alquiler reducido o cesión")),
  densidad    = factor(DENSIDAD, 1:3, c("Zona densamente poblada", "Zona intermedia", "Zona poco poblada")),
  municipio   = factor(TAMAMU, 1:5, c("100.000 hab. o más", "50.000 a 100.000", "20.000 a 50.000", "10.000 a 20.000", "Menos de 10.000")),
  fuente      = factor(fcase(FUENPRIN == 2, "Trabajo por cuenta ajena", FUENPRIN == 1, "Trabajo por cuenta propia",
                             FUENPRIN == 3, "Pensión de jubilación", FUENPRIN %in% 4:7, "Otras pensiones y prestaciones",
                             default = "Rentas y otros ingresos"),
                       levels = c("Trabajo por cuenta ajena", "Trabajo por cuenta propia", "Pensión de jubilación",
                                  "Otras pensiones y prestaciones", "Rentas y otros ingresos")),
  tipo_hogar  = factor(fcase(TIPHOGAR1 == 1, "Una persona de 65 o más", TIPHOGAR1 %in% 2:3, "Una persona menor de 65",
                             TIPHOGAR1 == 4, "Un adulto con niños", TIPHOGAR1 == 5, "Pareja sin hijos, 65 o más",
                             TIPHOGAR1 == 6, "Pareja sin hijos, menores de 65", TIPHOGAR1 %in% 7:9, "Pareja con hijos menores de 16",
                             default = "Otros hogares con hijos mayores u otros"),
                       levels = c("Una persona de 65 o más", "Una persona menor de 65", "Un adulto con niños",
                                  "Pareja sin hijos, 65 o más", "Pareja sin hijos, menores de 65",
                                  "Pareja con hijos menores de 16", "Otros hogares con hijos mayores u otros")),
  calefaccion = factor(fcase(CALEF == 6, "Sin calefacción", FUENCALE == 1, "Electricidad", FUENCALE == 2, "Gas natural",
                             FUENCALE == 3, "Gas licuado (butano o propano)", FUENCALE == 4, "Gasóleo de calefacción",
                             default = "Leña, carbón u otras"),
                       levels = c("Gas natural", "Electricidad", "Gas licuado (butano o propano)", "Gasóleo de calefacción",
                                  "Leña, carbón u otras", "Sin calefacción")),
  nacido      = factor(fifelse(PAISNACSP == 1, "Nacido en España", "Nacido en el extranjero"),
                       levels = c("Nacido en España", "Nacido en el extranjero")),
  estudios    = factor(ESTUDREDSP, 1:4, c("Hasta primaria", "Secundaria 1.ª etapa", "Secundaria 2.ª etapa", "Superior"))
)]

# Deciles y quintiles de gasto monetario equivalente, ponderados por hogares
cortes_d <- wquant(h$gasto_eq, h$FACTOR, seq(0.1, 0.9, 0.1))
h[, decil := factor(findInterval(gasto_eq, cortes_d, left.open = TRUE) + 1, levels = 1:10)]
h[, quintil := factor((as.integer(decil) + 1) %/% 2, levels = 1:5, labels = paste0("Q", 1:5))]

# Gasto por producto y cesta ---------------------------------------------------------
g <- fread(file.path(dir_epf, sprintf("EPFgastos_%d.tab", anio_cesta)), select = c("NUMERO", "CODIGO", "GASTMON"),
           colClasses = list(character = c("NUMERO", "CODIGO")))
g <- g[!is.na(GASTMON) & GASTMON > 0]
g <- merge(g, map[, .(CODIGO = cod, cod_ipc)], by = "CODIGO", all.x = TRUE)
if (anyNA(g$cod_ipc)) stop("Productos sin índice asignado: ", paste(unique(g[is.na(cod_ipc), CODIGO]), collapse = ", "))
g[, componente := componente(CODIGO)]
g[, s := GASTMON / sum(GASTMON), by = NUMERO]          # proporción del gasto del hogar en cada producto

# Peso de cada componente en la cesta de cada hogar
pesos_comp <- dcast(g[, .(s = sum(s)), by = .(NUMERO, componente)], NUMERO ~ componente, value.var = "s", fill = 0)
setnames(pesos_comp, orden_comp, paste0("w_", c("alim", "energia", "carbur", "alquiler", "restaur", "resto")), skip_absent = TRUE)
h <- merge(h, pesos_comp, by = "NUMERO", all.x = TRUE)

cat("Hogares:", nrow(h), "| hogares que representan (millones):", round(sum(h$FACTOR) / 1e6, 2), "\n")
cat("Gasto monetario medio por hogar:", round(wmean(h$gasto_hogar, h$FACTOR)), "euros\n")
cat("Líneas de gasto con importe monetario:", nrow(g), "\n")
cat("\nPeso medio de cada componente en la cesta, por quintil de gasto equivalente (%):\n")
print(h[, lapply(.SD, function(x) round(100 * wmean(x, FACTOR), 1)), by = quintil,
        .SDcols = patterns("^w_")][order(quintil)])

saveRDS(h, file.path(ruta_datos, "hogares.rds"))
saveRDS(g[, .(NUMERO, CODIGO, cod_ipc, componente, s)], file.path(ruta_datos, "cestas.rds"))
