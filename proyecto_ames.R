# =====================================================================
# Proyecto final de Estadística Avanzada: Ames Housing
# Script generado a partir de Proyecto_Estadistica.ipynb (mismo código, sin salidas)
# Ejecutar completo:  Rscript proyecto_ames.R   (las gráficas se guardan en Rplots.pdf)
# o en RStudio:       source("proyecto_ames.R", echo = TRUE)
# =====================================================================


# ============================================================
# Proyecto final de Estadística Avanzada: Ames Housing
# Integrantes: Mexica Contreras Yaretzi · Santiago Trejo Edna Jania
# Profesor: Alejandro López Gómez
# Pregunta: una vez que sabemos el tamaño de una casa, ¿qué más paga el mercado y cuánto?


# ============================================================
# Índice
# | Sección | Qué responde |
# |---|---|
# | 1. Datos y limpieza | Qué se le hizo al dataset y por qué |
# | 2. Análisis exploratorio | De qué depende el precio: tamaño, edad, barrio; y qué pasa a igual tamaño |
# | 3. PCA | Cuáles variables representan el tamaño |
# | 4–5. Partición y regresión simple | Cuánto explica el área sola (línea base) |
# | 6. Regresión por bloques | Qué agrega cada bloque después del tamaño; forma de la edad (polinomios y splines) |
# | 7. Mínimos cuadrados con pesos | Cuánto paga el mercado por cada característica, corrigiendo el abanico |
# | 8. Selección de variables | Si las variables elegidas por el PCA son las correctas |
# | 9. Ridge | Ridge con todas las columnas contra MCO; estabilidad de los coeficientes |
# | 10. LASSO | Qué columnas descarta; MCO, ridge y LASSO comparados |
# | 11. Modelos lineales generalizados | Logística: qué distingue a las casas de lujo; Poisson: el precio en 9 categorías |
# | 12. Errores en prueba | Comparación de todos los modelos del precio; precio real contra predicho |


# ============================================================
# 0. Configuración

options(repr.plot.width = 12, repr.plot.height = 6, scipen = 6)
paquetes <- c("modeldata", "AmesHousing", "glmnet", "leaps")
for (p in paquetes) if (!requireNamespace(p, quietly = TRUE)) install.packages(p, repos = "https://cloud.r-project.org")
library(splines); library(boot); library(glmnet); library(leaps)

data(ames, package = "modeldata"); ames <- as.data.frame(ames)   # versión limpia (la que se usa)
raw <- as.data.frame(AmesHousing::ames_raw)                      # versión original (solo para comparar)
c(filas = nrow(ames), columnas = ncol(ames))


# ============================================================
# 1. Datos y limpieza

norm <- function(x) gsub("[^a-z0-9]", "", tolower(x))
rc <- function(nombre) raw[[which(norm(names(raw)) == norm(nombre))]]
na_v <- function(z) sum(is.na(z) | (is.character(z) & trimws(z) == ""))
cat("Mismo orden de filas:", isTRUE(all(rc("SalePrice") == ames$Sale_Price)), "\n")

data.frame(variable = c("Garage_Type", "Bsmt_Cond", "Fireplace_Qu", "Pool_QC"),
           vacios_original = c(na_v(rc("Garage Type")), na_v(rc("Bsmt Cond")), na_v(rc("Fireplace Qu")), na_v(rc("Pool QC"))),
           etiqueta_limpia = c(sum(ames$Garage_Type == "No_Garage"), sum(ames$Bsmt_Cond == "No_Basement"),
                               sum(ames$Fireplaces == 0), sum(ames$Pool_QC == "No_Pool")))

c(Lot_Frontage_vacios_original = sum(is.na(rc("Lot Frontage"))), ceros_en_limpia = sum(ames$Lot_Frontage == 0))
table(ames$BsmtFin_SF_1)        # debería ser un área, pero solo toma valores de 0 a 7


# --- Columnas que no trae la versión limpia ---

ren <- c("1stflrsf" = "firstflrsf", "2ndflrsf" = "secondflrsf", "yrsold" = "yearsold", "3ssnporch" = "threeseasonporch")
nr <- norm(names(raw)); nr[nr %in% names(ren)] <- ren[nr[nr %in% names(ren)]]
perdidas <- setdiff(names(raw)[!nr %in% norm(names(ames))], c("Order", "PID"))
esc <- c(Po = 1, Fa = 2, TA = 3, Gd = 4, Ex = 5)
a_num <- function(z) if (is.numeric(z)) z else { v <- esc[trimws(z)]; v[is.na(v)] <- 0; as.numeric(v) }
data.frame(columna_solo_en_cruda = perdidas,
           correlacion_con_precio = sapply(perdidas, function(v) round(cor(a_num(raw[[v]]), raw$SalePrice, use = "complete.obs"), 2)),
           row.names = NULL)
c(columnas_cruda = ncol(raw), columnas_limpia = ncol(ames))
names(ames)[!norm(names(ames)) %in% nr]     # columnas que agregó la limpia


# --- 1.1 Datos faltantes en la versión cruda ---

vac <- sapply(raw, na_v)
vac <- sort(vac[vac > 0], decreasing = TRUE)
estructural <- grepl("Alley|Bsmt|Fireplace|Garage|Pool|Fence|Misc Feature", names(vac))
data.frame(variable = names(vac), vacios = as.vector(vac), porcentaje = round(100 * as.vector(vac) / nrow(raw), 1),
           significado = ifelse(estructural, "la casa no tiene eso", "dato faltante real"), row.names = NULL)
c(variables_con_vacios = length(vac), vacios_que_significan_no_tiene = sum(vac[estructural]), vacios_reales = sum(vac[!estructural]))


# --- 1.2 Qué pasaría si usáramos la versión cruda ---

vacio <- sapply(raw, function(z) is.na(z) | (is.character(z) & trimws(z) == ""))
c(casas = nrow(raw), casas_sin_ningun_vacio = sum(rowSums(vacio) == 0))

d_raw <- data.frame(precio = rc("SalePrice"), area = rc("Gr Liv Area"), frente = rc("Lot Frontage"),
                    garaje = rc("Garage Type"), sotano = rc("Bsmt Cond"))
d_raw[] <- lapply(d_raw, function(z) { if (is.character(z)) z[trimws(z) == ""] <- NA; z })
m_raw <- lm(precio ~ area + frente + garaje + sotano, data = d_raw)
m_limpia <- lm(Sale_Price ~ Gr_Liv_Area + Lot_Frontage + Garage_Type + Bsmt_Cond, data = ames)
c(casas_totales = nrow(d_raw), casas_que_usa_lm_cruda = nobs(m_raw), casas_que_usa_lm_limpia = nobs(m_limpia))

moda <- names(which.max(table(d_raw$garaje)))
c(moda_tipo_garaje = moda, casas_sin_garaje_que_quedarian_con_garaje = sum(is.na(d_raw$garaje)))
table(garaje_limpia = ames$Garage_Type)

data.frame(variable = c("Overall Qual (solo en la cruda)", "Gr Liv Area"),
           correlacion_con_precio = round(c(cor(rc("Overall Qual"), rc("SalePrice")), cor(rc("Gr Liv Area"), rc("SalePrice"))), 3))


# --- 1.3 Valores atípicos ---

par(mfrow = c(1, 2))
bp_p <- boxplot(ames$Sale_Price / 1000, main = "Precio (miles USD)", col = "lightblue")
bp_a <- boxplot(ames$Gr_Liv_Area, main = "Área habitable (ft²)", col = "lightblue")
par(mfrow = c(1, 1))
c(atipicos_precio = length(bp_p$out), atipicos_area = length(bp_a$out))

atip <- ames$Gr_Liv_Area > 4000
plot(ames$Gr_Liv_Area, ames$Sale_Price / 1000, pch = 16, cex = .5, col = ifelse(atip, "red", rgb(0, 0, 0, .3)),
     xlab = "Área habitable (ft²)", ylab = "Precio (miles USD)", main = "Casas de más de 4000 ft² (en rojo)")
ames[atip, c("Gr_Liv_Area", "Sale_Price", "Sale_Condition", "Neighborhood")]

m_con <- lm(Sale_Price ~ Gr_Liv_Area, data = ames)
m_sin <- lm(Sale_Price ~ Gr_Liv_Area, data = ames[!atip, ])
plot(ames$Gr_Liv_Area, ames$Sale_Price / 1000, pch = 16, cex = .5, col = ifelse(atip, "red", rgb(0, 0, 0, .3)),
     xlab = "Área habitable (ft²)", ylab = "Precio (miles USD)", main = "Recta con y sin las 5 casas de más de 4000 ft²")
abline(coef(m_con) / 1000, col = "blue", lwd = 2); abline(coef(m_sin) / 1000, col = "magenta", lwd = 2)
legend("topleft", c("con las 5 casas", "sin las 5 casas"), col = c("blue", "magenta"), lwd = 2)
round(rbind(con_las_5 = coef(m_con), sin_las_5 = coef(m_sin)), 1)


# --- 1.4 Preparación ---

dat <- ames[ames$Gr_Liv_Area <= 4000, ]
dat$BsmtFin_SF_1 <- dat$Total_Bsmt_SF - dat$BsmtFin_SF_2 - dat$Bsmt_Unf_SF
lf0 <- dat$Lot_Frontage == 0
med_barrio <- tapply(dat$Lot_Frontage[!lf0], droplevels(dat$Neighborhood[!lf0]), median)
dat$Lot_Frontage[lf0] <- med_barrio[as.character(dat$Neighborhood[lf0])]
dat$Lot_Frontage[is.na(dat$Lot_Frontage)] <- median(dat$Lot_Frontage[!lf0])
dat$Edad <- pmax(dat$Year_Sold - dat$Year_Built, 0)

barrios <- table(dat$Neighborhood)
dat$Neighborhood <- as.character(dat$Neighborhood)
dat$Neighborhood[dat$Neighborhood %in% names(barrios)[barrios < 10]] <- "Otro"
dat$Neighborhood <- relevel(factor(dat$Neighborhood), ref = "North_Ames")
dat <- droplevels(dat)
c(casas = nrow(dat), columnas = ncol(dat))

# Variables explicativas: cuántas son numéricas y categóricas, y cuántas columnas generan en la matriz de diseño
expl <- setdiff(names(dat), "Sale_Price")
es_num <- sapply(dat[, expl], is.numeric)
c(variables_explicativas = length(expl), numericas = sum(es_num), categoricas = sum(!es_num))
cols_cat <- sapply(dat[, expl[!es_num]], nlevels) - 1     # una categórica con k niveles da k - 1 columnas de 0 y 1
c(columnas_numericas = sum(es_num), columnas_categoricas = sum(cols_cat), total = sum(es_num) + sum(cols_cat))
sort(cols_cat, decreasing = TRUE)
# ¿El área habitable es exactamente primer piso + segundo piso en esta versión?
c(casas_donde_no_es_la_suma = sum(dat$Gr_Liv_Area != dat$First_Flr_SF + dat$Second_Flr_SF))


# ============================================================
# 2. Análisis exploratorio

# --- 2.1 Precio ---

summary(dat$Sale_Price)
hist(dat$Sale_Price / 1000, breaks = 50, col = "grey80", main = "Precio de venta", xlab = "miles de USD")


# --- 2.2 Precio y tamaño ---

plot(dat$Gr_Liv_Area, dat$Sale_Price / 1000, pch = 16, cex = .4, col = rgb(0, 0, 1, .3),
     xlab = "Área habitable (ft²)", ylab = "Precio (miles USD)", main = "Precio vs área habitable")
q_area <- cut(dat$Gr_Liv_Area, quantile(dat$Gr_Liv_Area, 0:5 / 5), include.lowest = TRUE)
data.frame(grupo_area_20pct = levels(q_area), desviacion_precio = round(as.vector(tapply(dat$Sale_Price, q_area, sd))))


# --- 2.3 Precio y edad ---

plot(dat$Edad, dat$Sale_Price / 1000, pch = 16, cex = .4, col = rgb(0, .5, 0, .3),
     xlab = "Edad al venderse (años)", ylab = "Precio (miles USD)", main = "Precio vs edad")
lines(lowess(dat$Edad, dat$Sale_Price / 1000), col = "red", lwd = 2)

hist(dat$Edad, breaks = seq(0, 140, 5), col = "grey80", main = "Edad de las casas al venderse", xlab = "Edad (años)", ylab = "Casas")
abline(v = mean(dat$Edad), col = "red", lwd = 2)
c(media = round(mean(dat$Edad), 1), mediana = median(dat$Edad), varianza = round(var(dat$Edad)), varianza_entre_media = round(var(dat$Edad) / mean(dat$Edad), 1))
table(decada_de_construccion = cut(dat$Year_Built, seq(1870, 2010, 10), dig.lab = 4))


# --- 2.4 Precio por barrio ---

med_n <- sort(tapply(dat$Sale_Price, dat$Neighborhood, median))
par(mar = c(10, 4, 3, 1))
boxplot(Sale_Price / 1000 ~ factor(Neighborhood, levels = names(med_n)), data = dat, las = 2, cex.axis = .7,
        col = "lightblue", xlab = "", ylab = "Precio (miles USD)", main = "Precio por barrio")
par(mar = c(5, 4, 4, 2))


# --- 2.5 Correlación ---

num <- dat[, sapply(dat, is.numeric)]
num <- num[, setdiff(names(num), c("Year_Built", "Mo_Sold", "Year_Sold"))]
r_y <- sort(cor(num)[, "Sale_Price"][names(num) != "Sale_Price"])
par(mar = c(4, 10, 3, 1))
barplot(r_y, horiz = TRUE, las = 1, cex.names = .65, col = ifelse(r_y > 0, "steelblue", "tomato"),
        main = "Correlación con el precio", xlab = "r")
par(mar = c(5, 4, 4, 2))
R <- cor(num[, names(num) != "Sale_Price"]); R[lower.tri(R, diag = TRUE)] <- NA
w <- which(abs(R) > .6, arr.ind = TRUE)
pares <- data.frame(var1 = rownames(R)[w[, 1]], var2 = colnames(R)[w[, 2]], r = round(R[w], 3))
pares[order(-abs(pares$r)), ]

vh <- c("Sale_Price", names(sort(r_y[abs(r_y) > .4], decreasing = TRUE)))
Rh <- cor(dat[, vh]); k <- length(vh)
par(mar = c(9, 9, 3, 1))
image(1:k, 1:k, Rh[, k:1], zlim = c(-1, 1), col = colorRampPalette(c("#2166ac", "white", "#b2182b"))(41),
      axes = FALSE, xlab = "", ylab = "", main = "Matriz de correlación (variables con |r| > 0.4 con el precio)")
axis(1, 1:k, vh, las = 2, cex.axis = .7); axis(2, 1:k, rev(vh), las = 1, cex.axis = .7)
text(rep(1:k, k), rep(1:k, each = k), sprintf("%.2f", Rh[, k:1]), cex = .6)
par(mar = c(5, 4, 4, 2))


# --- 2.6 Precio por pie cuadrado ---

pft2 <- dat$Sale_Price / dat$Gr_Liv_Area
summary(pft2)
med_ft2 <- sort(tapply(pft2, dat$Neighborhood, median))
par(mar = c(10, 4, 3, 1))
boxplot(pft2 ~ factor(dat$Neighborhood, levels = names(med_ft2)), las = 2, cex.axis = .7, col = "lightgreen",
        xlab = "", ylab = "USD por ft²", main = "Precio por pie cuadrado por barrio")
par(mar = c(5, 4, 4, 2))
plot(dat$Edad, pft2, pch = 16, cex = .4, col = rgb(0, .5, 0, .3), xlab = "Edad (años)", ylab = "USD por ft²",
     main = "Precio por pie cuadrado contra edad")
lines(lowess(dat$Edad, pft2), col = "red", lwd = 2)
c(cor_pft2_area = round(cor(pft2, dat$Gr_Liv_Area), 2), cor_pft2_edad = round(cor(pft2, dat$Edad), 2))

# ¿Qué tanto el orden de los barrios por precio/ft² repite su orden por precio y por edad?
med_p <- tapply(dat$Sale_Price, dat$Neighborhood, median)
med_e <- tapply(dat$Edad, dat$Neighborhood, median)
c(cor_precio_mediano_vs_precio_ft2 = round(cor(med_p, med_ft2[names(med_p)]), 2),
  cor_edad_mediana_vs_precio_ft2 = round(cor(med_e, med_ft2[names(med_p)]), 2))


# --- 2.7 Tipo de construcción, condición de venta y cocinas ---

par(mfrow = c(1, 2), mar = c(8, 4, 3, 1))
boxplot(pft2 ~ dat$Bldg_Type, las = 2, col = "lightblue", xlab = "", ylab = "USD por ft²", main = "Por tipo de construcción")
boxplot(pft2 ~ dat$Sale_Condition, las = 2, col = "lightblue", xlab = "", ylab = "USD por ft²", main = "Por condición de venta")
par(mfrow = c(1, 1), mar = c(5, 4, 4, 2))
table(tipo = dat$Bldg_Type, cocinas = dat$Kitchen_AbvGr)
round(tapply(dat$Edad, dat$Sale_Condition, median))


# --- 2.8 Estado general y edad ---

par(mar = c(8, 4, 3, 1))
boxplot(Edad ~ Overall_Cond, data = dat, las = 2, col = "wheat", xlab = "", ylab = "Edad (años)", main = "Edad según el estado general")
par(mar = c(5, 4, 4, 2))
round(tapply(dat$Sale_Price, dat$Overall_Cond, median))


# --- 2.9 Año de venta ---

boxplot(Sale_Price / 1000 ~ Year_Sold, data = dat, col = "grey85", xlab = "Año de venta", ylab = "Precio (miles USD)",
        main = "Precio según el año de venta")
round(tapply(dat$Sale_Price, dat$Year_Sold, median))


# ============================================================
# 3. PCA

# --- 3.1 Variables numéricas, matriz de correlación ---

casi_const <- names(which(sapply(dat, function(z) max(table(z)) / length(z)) > .97))
excluir <- c("Sale_Price", "Year_Built", "Year_Sold", "Mo_Sold", "Longitude", "Latitude", casi_const)
vars_pca <- setdiff(names(dat)[sapply(dat, is.numeric)], excluir)
pca <- prcomp(dat[, vars_pca], scale. = TRUE)
summary(pca)$importance[, 1:10]
plot(pca$sdev^2, type = "b", pch = 16, xlab = "Componente", ylab = "Varianza", main = "Diagrama de sedimentación")
round(pca$rotation[order(pca$rotation[, 1]), 1:3], 2)

cortes <- quantile(dat$Sale_Price, 0:4 / 4)           # cuartiles del precio: puntos de corte
round(cortes)
etq <- paste0("G", 1:4, ": ", round(cortes[-5] / 1000, 1), "k–", round(cortes[-1] / 1000, 1), "k")
cuartil <- cut(dat$Sale_Price, cortes, include.lowest = TRUE, labels = etq)   # 4 grupos de 25 % de las casas
plot(pca$x[, 1:2], pch = 16, cex = .5, col = c("#2c7bb6", "#abd9e9", "#fdae61", "#d7191c")[cuartil],
     main = "Casas en PC1 y PC2 (color = grupo de precio, cortes en los cuartiles)")
legend("topright", levels(cuartil), col = c("#2c7bb6", "#abd9e9", "#fdae61", "#d7191c"), pch = 16)
cor(pca$x[, 1], dat$Sale_Price)

boxplot(pca$x[, 1] ~ cuartil, col = c("#2c7bb6", "#abd9e9", "#fdae61", "#d7191c"), xlab = "Grupo de precio (25 % de las casas cada uno)", ylab = "PC1",
        main = "Valor de PC1 en cada grupo de precio")
round(tapply(pca$x[, 1], cuartil, median), 2)


# --- 3.2 Cuántos componentes y para qué ---

ev <- pca$sdev^2
acum <- cumsum(ev) / sum(ev)
data.frame(criterio = c("eigenvalor mayor a 1", "80 % de varianza acumulada", "solo PC1"),
           componentes = c(sum(ev > 1), which(acum >= 0.8)[1], 1),
           varianza_explicada_pct = round(100 * c(acum[sum(ev > 1)], acum[which(acum >= 0.8)[1]], acum[1]), 1))

sc <- pca$x[, 1:2]; ld <- pca$rotation[, 1:2]
top <- union(names(sort(sqrt(ld[, 1]^2 + ld[, 2]^2), decreasing = TRUE))[1:10], "Edad")
k <- 0.8 * max(abs(sc)) / max(abs(ld[top, ]))
plot(sc, pch = 16, cex = .4, col = adjustcolor(c("#2c7bb6", "#abd9e9", "#fdae61", "#d7191c")[cuartil], .5),
     xlab = sprintf("PC1 (%.1f %%)", 100 * acum[1]), ylab = sprintf("PC2 (%.1f %%)", 100 * (acum[2] - acum[1])),
     main = "Biplot: casas (puntos) y variables (flechas)")
arrows(0, 0, ld[top, 1] * k, ld[top, 2] * k, length = .08, lwd = 1.5)
text(ld[top, 1] * k * 1.12, ld[top, 2] * k * 1.12, top, cex = .7)
legend("bottomleft", levels(cuartil), col = c("#2c7bb6", "#abd9e9", "#fdae61", "#d7191c"), pch = 16, title = "Grupo de precio (cortes en cuartiles)")


# --- 3.3 El PCA elige las variables de tamaño ---

c(variables_en_el_PCA = length(vars_pca), peso_si_todas_pesaran_igual = round(1 / sqrt(length(vars_pca)), 2))
pc1 <- sort(abs(pca$rotation[, 1]), decreasing = TRUE)
cand_tam <- names(pc1[pc1 >= 0.25])
vars_tam <- c()
for (v in cand_tam) {
  if (length(vars_tam) == 0 || max(abs(cor(dat[[v]], dat[, vars_tam, drop = FALSE]))) < 0.75) vars_tam <- c(vars_tam, v)
}
data.frame(variable = cand_tam, peso_PC1 = round(pca$rotation[cand_tam, 1], 2), elegida = cand_tam %in% vars_tam)
round(pca$rotation[order(-abs(pca$rotation[, 3]))[1:5], 3], 2)   # variables con más peso en PC3
round(cor(dat[, cand_tam]), 2)   # correlaciones entre las candidatas


# ============================================================
# 4. Entrenamiento y prueba

set.seed(2026)
idx <- sample(nrow(dat), round(0.8 * nrow(dat)))
train <- dat[idx, ]; test <- dat[-idx, ]
niveles_estado <- c("Very_Poor", "Poor", "Fair", "Below_Average", "Average", "Above_Average", "Good", "Very_Good", "Excellent", "Very_Excellent")
train$Estado <- match(as.character(train$Overall_Cond), niveles_estado)
test$Estado  <- match(as.character(test$Overall_Cond), niveles_estado)
stopifnot(!anyNA(train$Estado), !anyNA(test$Estado))

resultados <- data.frame()
rmse <- function(m, d = test) sqrt(mean((d$Sale_Price - predict(m, d))^2))
guardar <- function(nombre, pred) {
  pred <- as.numeric(pred)
  fila <- data.frame(modelo = nombre, RMSE = round(sqrt(mean((test$Sale_Price - pred)^2))),
                     R2 = round(cor(test$Sale_Price, pred)^2, 3))
  resultados <<- rbind(resultados[resultados$modelo != nombre, ], fila)
  fila
}
c(entrenamiento = nrow(train), prueba = nrow(test))


# ============================================================
# 5. Regresión simple (línea base)

fit0 <- lm(Sale_Price ~ Gr_Liv_Area, data = train)
summary(fit0)
cat(sprintf("Ecuación: precio = %.0f + %.1f * Gr_Liv_Area\n", coef(fit0)[1], coef(fit0)[2]))
guardar("Simple: área", predict(fit0, test))


# ============================================================
# 6. Regresión múltiple por bloques

# --- 6.1 Bloque 1: tamaño (variables del PCA) ---

b1 <- lm(reformulate(vars_tam, "Sale_Price"), data = train)
summary(b1)


# --- 6.2 Residuos contra cada variable ---

m_res <- lm(reformulate(c(vars_tam, "Edad"), "Sale_Price"), data = train)
rr <- resid(m_res) / 1000
par(mfrow = c(2, 3))
for (v in c("Edad", "Gr_Liv_Area", "Garage_Cars", "First_Flr_SF")) {
  plot(train[[v]], rr, pch = 16, cex = .3, col = rgb(0, 0, 0, .3), xlab = v, ylab = "Residuo (miles USD)", main = v)
  abline(h = 0, col = "grey50"); lines(lowess(train[[v]], rr), col = "red", lwd = 2)
}
boxplot(rr ~ train$Estado, col = "wheat", xlab = "Estado (no está en el modelo)", ylab = "Residuo (miles USD)", main = "Estado")
abline(h = 0, col = "grey50")
plot(fitted(m_res) / 1000, rr, pch = 16, cex = .3, col = rgb(0, 0, 0, .3), xlab = "Precio ajustado (miles USD)",
     ylab = "Residuo (miles USD)", main = "Ajustados")
abline(h = 0, col = "grey50"); lines(lowess(fitted(m_res) / 1000, rr), col = "red", lwd = 2)
par(mfrow = c(1, 1))


# --- 6.3 Forma de la edad ---

lim <- range(dat$Edad)
nodos_iguales <- function(K) seq(lim[1], lim[2], length = K + 2)[-c(1, K + 2)]
ed_g <- seq(lim[1], lim[2], length = 200)
K_set <- c(3, 5, 7, 9); cols <- c("red", "green3", "blue", "magenta")
par(mfrow = c(1, 2))
for (g in c(1, 3)) {
  plot(train$Edad, train$Sale_Price / 1000, pch = 16, cex = .3, col = "grey75", xlab = "Edad (años)", ylab = "Precio (miles USD)",
       main = paste(ifelse(g == 1, "Spline lineal", "Spline cúbico"), "con K nodos (edad sola)"))
  for (j in seq_along(K_set)) {
    m <- lm(Sale_Price ~ bs(Edad, knots = nodos_iguales(K_set[j]), degree = g, Boundary.knots = lim), data = train)
    lines(ed_g, predict(m, data.frame(Edad = ed_g)) / 1000, col = cols[j], lwd = 2)
  }
  legend("topright", paste0("K=", K_set), col = cols, lwd = 2)
}
par(mfrow = c(1, 1))

nod <- list(); for (k in c(3, 5, 7)) nod[[paste0("K", k)]] <- nodos_iguales(k)
nod$Q3 <- quantile(train$Edad, c(.25, .5, .75))
formas <- c("recta" = "Edad", "polinomio grado 2" = "poly(Edad, 2)", "polinomio grado 3" = "poly(Edad, 3)")
for (k in c(3, 5, 7)) {
  formas[paste0("spline lineal K=", k)] <- sprintf("bs(Edad, knots = nod$K%d, degree = 1, Boundary.knots = lim)", k)
  formas[paste0("spline cúbico K=", k)] <- sprintf("bs(Edad, knots = nod$K%d, degree = 3, Boundary.knots = lim)", k)
}
formas["spline cúbico K=3 en cuartiles"] <- "bs(Edad, knots = nod$Q3, degree = 3, Boundary.knots = lim)"
resto <- c(vars_tam, "Neighborhood", "Estado", "Fireplaces", "Kitchen_AbvGr")
mitad_por_barrio <- function() unlist(tapply(seq_len(nrow(train)), train$Neighborhood, function(z) z[sample(length(z), ceiling(length(z) / 2))]))
set.seed(17)
err_sub <- replicate(100, {
  i <- mitad_por_barrio()
  sapply(formas, function(f) {
    m <- lm(reformulate(c(resto, f), "Sale_Price"), data = train[i, ])
    sqrt(mean((train$Sale_Price[-i] - predict(m, train[-i, ]))^2))
  })
})
par(mar = c(9, 5, 3, 1))
boxplot(t(err_sub) / 1000, las = 2, cex.axis = .75, col = "lightblue", ylab = "RMSE en la otra mitad (miles USD)",
        main = "Forma de la edad: error en 100 submuestras", ylim = c(28, 36))   # fuera de vista: submuestras inestables
par(mar = c(5, 4, 4, 2))

columnas <- sapply(formas, function(f) length(coef(lm(reformulate(f, "Sale_Price"), data = train))) - 1)
tabla_formas <- data.frame(forma = names(formas), columnas_de_edad = columnas,
                           RMSE_mediana = round(apply(err_sub, 1, median)), RMSE_desv = round(apply(err_sub, 1, sd)),
                           row.names = NULL)
tabla_formas
mejor <- min(tabla_formas$RMSE_mediana)
cerca <- tabla_formas$RMSE_mediana <= 1.005 * mejor          # a menos de 0.5 % del mejor
f_edad <- formas[cerca][which.min(columnas[cerca])]           # la más simple de esas
c(menor_error = tabla_formas$forma[which.min(tabla_formas$RMSE_mediana)], elegida = names(f_edad))

m_e <- lm(reformulate(f_edad, "Sale_Price"), data = train)
pr <- predict(m_e, data.frame(Edad = ed_g), se = TRUE)
plot(train$Edad, train$Sale_Price / 1000, pch = 16, cex = .3, col = "grey75", xlab = "Edad (años)", ylab = "Precio (miles USD)",
     main = paste("Forma elegida:", names(f_edad), "(edad sola, con bandas de 2 errores estándar)"))
lines(ed_g, pr$fit / 1000, lwd = 2)
lines(ed_g, (pr$fit + 2 * pr$se.fit) / 1000, lty = 2); lines(ed_g, (pr$fit - 2 * pr$se.fit) / 1000, lty = 2)
nodos_e <- if (grepl("nod\\$", f_edad)) nod[[sub(".*nod\\$(K[0-9]+|Q3).*", "\\1", f_edad)]] else NULL
if (!is.null(nodos_e)) abline(v = nodos_e, lty = 3, col = "grey40")


# --- 6.4 Bloques 2, 3 y 4 ---

b2 <- lm(reformulate(c(vars_tam, f_edad), "Sale_Price"), data = train)
b3 <- update(b2, . ~ . + Neighborhood)
b4 <- update(b3, . ~ . + Estado + Fireplaces + Kitchen_AbvGr)
summary(b4)$coefficients[c(vars_tam, "Estado", "Fireplaces", "Kitchen_AbvGr"), ]
for (k in 1:4) guardar(paste("Bloque", k), predict(list(b1, b2, b3, b4)[[k]], test))


# --- 6.5 Error de cada bloque ---

bloques <- list("1 tamaño" = b1, "2 + edad" = b2, "3 + barrio" = b3, "4 + estado y extras" = b4)
set.seed(17)
cv_bloque <- sapply(bloques, function(m) sqrt(cv.glm(train, glm(formula(m), data = train), K = 10)$delta[1]))
tabla_bloques <- data.frame(bloque = names(bloques),
                            R2_ajustado = round(sapply(bloques, function(m) summary(m)$adj.r.squared), 3),
                            RMSE_validacion_cruzada = round(cv_bloque),
                            RMSE_prueba = round(sapply(bloques, rmse)), row.names = NULL)
tabla_bloques
plot(1:4, cv_bloque / 1000, type = "b", pch = 16, xaxt = "n", xlab = "", ylab = "RMSE de validación cruzada (miles USD)",
     main = "Error al agregar bloques", ylim = c(0, max(cv_bloque) / 1000))
axis(1, at = 1:4, labels = names(bloques))
anova(b1, b2, b3, b4)
par(mfrow = c(2, 2)); plot(b4); par(mfrow = c(1, 1))


# --- 6.6 Diagnóstico del bloque 4 ---

cortes_q <- quantile(fitted(b4), 0:5 / 5)             # quintiles del precio predicho: puntos de corte
round(cortes_q)
quintil <- cut(fitted(b4), cortes_q, include.lowest = TRUE, labels = paste0("G", 1:5))   # 5 grupos de 20 % de las casas
sd_mco <- tapply(resid(b4), quintil, sd)
round(sd_mco)

grandes <- order(-abs(rstandard(b4)))[1:6]
data.frame(casa = rownames(train)[grandes], precio = train$Sale_Price[grandes], ajustado = round(fitted(b4)[grandes]),
           area = train$Gr_Liv_Area[grandes], barrio = train$Neighborhood[grandes], edad = train$Edad[grandes],
           tipo_venta = train$Sale_Condition[grandes], residuo_estandarizado = round(rstandard(b4)[grandes], 1), row.names = NULL)

cook <- cooks.distance(b4)
c(cook_maximo = round(max(cook), 3), casas_con_cook_mayor_a_0.5 = sum(cook > 0.5))
alto <- order(-hatvalues(b4))[1:6]
data.frame(casa = rownames(train)[alto], apalancamiento = round(hatvalues(b4)[alto], 3), barrio = train$Neighborhood[alto],
           casas_en_su_barrio = as.vector(table(train$Neighborhood)[as.character(train$Neighborhood[alto])]),
           cocinas = train$Kitchen_AbvGr[alto], estado = train$Estado[alto], edad = train$Edad[alto],
           residuo_estandarizado = round(rstandard(b4)[alto], 1), cook = round(cook[alto], 3), row.names = NULL)

# VIF: cuánto se infla la varianza de cada coeficiente por la colinealidad con todas las demás columnas
Xb4 <- model.matrix(b4)[, -1]
vif <- diag(solve(cor(Xb4)))
es_barrio <- grepl("^Neighborhood", names(vif))
round(c(vif[!es_barrio], barrio_maximo = max(vif[es_barrio])), 1)


# --- 6.7 Aporte de cada bloque cuando entra al final ---

quitar <- list("tamaño" = vars_tam, "edad" = f_edad, "barrio" = "Neighborhood", "estado y extras" = c("Estado", "Fireplaces", "Kitchen_AbvGr"))
todas <- c(vars_tam, f_edad, "Neighborhood", "Estado", "Fireplaces", "Kitchen_AbvGr")
set.seed(17); cv_b4 <- sqrt(cv.glm(train, glm(formula(b4), data = train), K = 10)$delta[1])
aporte <- t(sapply(names(quitar), function(b) {
  m <- lm(reformulate(setdiff(todas, quitar[[b]]), "Sale_Price"), data = train)
  a <- anova(m, b4)
  set.seed(17); cv_m <- sqrt(cv.glm(train, glm(formula(m), data = train), K = 10)$delta[1])
  c(columnas = a$Df[2], F = round(a$F[2], 1), p = signif(a$"Pr(>F)"[2], 3),
    RMSE_cv_sin_el_bloque = round(cv_m), aumento_cv = round(cv_m - cv_b4))
}))
c(RMSE_cv_bloque4_completo = round(cv_b4))
aporte


# --- 6.8 ¿Importa el año de venta? ---

b4_anio <- update(b4, . ~ . + factor(Year_Sold))
anova(b4, b4_anio)
round(coef(b4_anio)[grep("Year_Sold", names(coef(b4_anio)))])
c(RMSE_prueba_bloque4 = round(rmse(b4)), RMSE_prueba_con_anio = round(rmse(b4_anio)))


# ============================================================
# 7. Mínimos cuadrados con pesos

pesos <- 1 / lm(abs(resid(b4)) ~ fitted(b4))$fitted.values^2
wls <- lm(formula(b4), data = train, weights = pesos)
par(mfrow = c(1, 2))
plot(fitted(b4) / 1000, resid(b4), pch = 16, cex = .4, col = rgb(0, 0, 0, .3),
     xlab = "Precio ajustado (miles USD)", ylab = "Residuo", main = "Antes: residuos de MCO")
abline(h = 0, col = "red")
plot(fitted(wls) / 1000, resid(wls) * sqrt(pesos), pch = 16, cex = .4, col = rgb(0, 0, 0, .3),
     xlab = "Precio ajustado (miles USD)", ylab = "Residuo ponderado", main = "Después: residuos ponderados (MCP)")
abline(h = 0, col = "red")
par(mfrow = c(1, 1))
sd_mcp <- tapply(resid(wls) * sqrt(pesos), quintil, sd)
data.frame(grupo_precio_predicho = names(sd_mco), sd_MCO = round(sd_mco), sd_MCP_ponderado = round(sd_mcp, 2),
           MCO_relativo_a_G1 = round(sd_mco / sd_mco[1], 1), MCP_relativo_a_G1 = round(sd_mcp / sd_mcp[1], 1), row.names = NULL)
guardar("MCP: bloques 1 a 4", predict(wls, test))
v <- c(vars_tam, "Estado", "Fireplaces", "Kitchen_AbvGr")
round(cbind(coef_MCO = coef(b4)[v], coef_MCP = coef(wls)[v],
            ee_MCO = summary(b4)$coefficients[v, 2], ee_MCP = summary(wls)$coefficients[v, 2]), 1)


# --- 7.1 Cuánto paga el mercado a igual tamaño ---

data.frame(caracteristica = c("Un punto más de estado general", "Una chimenea más", "Una cocina más"),
           dolares = round(coef(wls)[c("Estado", "Fireplaces", "Kitchen_AbvGr")]))

casa <- data.frame(t(sapply(train[, vars_tam], median)), Estado = median(train$Estado), Fireplaces = 0, Kitchen_AbvGr = 1,
                   Neighborhood = factor("North_Ames", levels = levels(train$Neighborhood)))
edades <- c(0, 10, 20, 40, 60, 80, 100)
p_edad <- predict(wls, cbind(casa[rep(1, length(edades)), ], Edad = edades))
data.frame(edad = edades, precio_estimado = round(p_edad), diferencia_vs_nueva = round(p_edad - p_edad[1]))

cb <- sort(coef(wls)[grep("Neighborhood", names(coef(wls)))])
round(c(head(cb, 3), tail(cb, 3)))


# --- 7.2 Curva de la edad ---

ed <- 0:max(train$Edad)
nueva <- cbind(casa[rep(1, length(ed)), ], Edad = ed)
p_mco <- predict(b4, nueva); p_mcp <- predict(wls, nueva)
plot(ed, p_mcp / 1000, type = "l", lwd = 2, col = "red", ylim = range(c(p_mco, p_mcp)) / 1000,
     xlab = "Edad (años)", ylab = "Precio estimado (miles USD)", main = "Precio de la misma casa a distintas edades")
lines(ed, p_mco / 1000, lwd = 2, lty = 2, col = "blue")
if (!is.null(nodos_e)) abline(v = nodos_e, lty = 3, col = "grey50"); rug(train$Edad)
legend("topright", c("MCP", "MCO"), col = c("red", "blue"), lty = c(1, 2), lwd = 2)


# --- 7.3 Barrios: precio contra lo que se paga por la ubicación ---

cb_all <- coef(wls)[grep("^Neighborhood", names(coef(wls)))]
bar <- data.frame(barrio = c("North_Ames", sub("Neighborhood", "", names(cb_all))), prima_ubicacion = c(0, round(cb_all)))
bar$casas <- as.vector(table(train$Neighborhood)[bar$barrio])
bar$precio_mediano <- round(as.vector(tapply(train$Sale_Price, train$Neighborhood, median)[bar$barrio]))
bar$area_mediana <- round(as.vector(tapply(train$Gr_Liv_Area, train$Neighborhood, median)[bar$barrio]))
bar$edad_mediana <- as.vector(tapply(train$Edad, train$Neighborhood, median)[bar$barrio])
bar$lugar_precio <- rank(-bar$precio_mediano); bar$lugar_prima <- rank(-bar$prima_ubicacion)
bar <- bar[order(-bar$precio_mediano), ]; rownames(bar) <- NULL
bar

plot(bar$precio_mediano / 1000, bar$prima_ubicacion / 1000, pch = 16, xlab = "Precio mediano del barrio (miles USD)",
     ylab = "Prima por ubicación, misma casa (miles USD)", main = "Precio del barrio contra prima por ubicación")
text(bar$precio_mediano / 1000, bar$prima_ubicacion / 1000, bar$barrio, cex = .6, pos = 3)
abline(h = 0, lty = 3)
cor(bar$precio_mediano, bar$prima_ubicacion)


# ============================================================
# 8. Selección de variables: PCA contra métodos clásicos

# --- 8.1 Mejor subconjunto y criterios ---

cand <- setdiff(vars_pca, "BsmtFin_SF_1")
d_bs <- train[, c("Sale_Price", cand)]; nv <- length(cand)
best <- regsubsets(Sale_Price ~ ., data = d_bs, nvmax = nv, really.big = TRUE)
s <- summary(best); nv <- length(s$bic)
par(mfrow = c(1, 3))
plot(s$adjr2, type = "l", xlab = "Número de variables", ylab = "R² ajustado"); points(which.max(s$adjr2), max(s$adjr2), col = "red", pch = 19)
plot(s$cp, type = "l", xlab = "Número de variables", ylab = "Cp"); points(which.min(s$cp), min(s$cp), col = "red", pch = 19)
plot(s$bic, type = "l", xlab = "Número de variables", ylab = "BIC"); points(which.min(s$bic), min(s$bic), col = "red", pch = 19)
par(mfrow = c(1, 1))
c(R2_ajustado = which.max(s$adjr2), Cp = which.min(s$cp), BIC = which.min(s$bic))
plot(best, scale = "bic")   # negro = la variable entra; arriba los mejores modelos

pred_rs <- function(obj, datos, id) { cf <- coef(obj, id = id); drop(model.matrix(Sale_Price ~ ., datos)[, names(cf)] %*% cf) }
set.seed(1); folds <- sample(rep(1:10, length.out = nrow(d_bs)))
err <- sapply(1:10, function(f) { bf <- regsubsets(Sale_Price ~ ., data = d_bs[folds != f, ], nvmax = nv, really.big = TRUE)
  sapply(1:nv, function(i) mean((d_bs$Sale_Price[folds == f] - pred_rs(bf, d_bs[folds == f, ], i))^2)) })
cv_media <- rowMeans(err)
plot(sqrt(cv_media) / 1000, type = "b", pch = 16, xlab = "Número de variables", ylab = "RMSE de validación cruzada (miles USD)")
k_cv <- which.min(cv_media)
k_simple <- min(which(cv_media <= 1.01 * min(cv_media)))   # el más simple con error casi igual al mínimo
points(c(k_simple, k_cv), sqrt(cv_media[c(k_simple, k_cv)]) / 1000, col = c("blue", "red"), pch = 19, cex = 1.5)
c(minimo_error = k_cv, mas_simple_casi_igual = k_simple)

k_bic <- which.min(s$bic)


# --- 8.2 Comparación con el PCA ---

d_te <- test[, c("Sale_Price", cand)]
m_pca <- lm(reformulate(c(vars_tam, "Edad"), "Sale_Price"), data = train)
metodos <- list(
  "PCA (tamaño + edad)"                        = list(vars = c(vars_tam, "Edad"), pred = predict(m_pca, test)),
  "Mejor subconjunto (BIC)"                    = list(vars = names(coef(best, k_bic))[-1], pred = pred_rs(best, d_te, k_bic)))
tabla_sel <- data.frame(metodo = names(metodos),
           num_variables = sapply(metodos, function(m) length(m$vars)),
           RMSE_prueba = sapply(metodos, function(m) round(sqrt(mean((test$Sale_Price - m$pred)^2)))),
           coinciden_con_PCA = sapply(metodos, function(m) sum(m$vars %in% c(vars_tam, "Edad"))), row.names = NULL)
tabla_sel
lapply(metodos, function(m) m$vars)


# ============================================================
# 9. Ridge

# --- 9.1 Ridge con todas las columnas contra MCO ---

X <- model.matrix(Sale_Price ~ ., data = dat)[, -1]
c(casas = nrow(dat), variables = ncol(dat) - 1, columnas_con_indicadoras = ncol(X))
Xtr <- X[idx, ]; Xte <- X[-idx, ]; ytr <- train$Sale_Price; ys <- ytr
grid <- 10^seq(10, -2, length = 100)

b_mco <- qr.coef(qr(cbind(1, Xtr)), ytr); b_mco[is.na(b_mco)] <- 0     # MCO (λ = 0); las columnas que son combinación exacta de otras quedan en 0
guardar("MCO con todas las columnas", cbind(1, Xte) %*% b_mco)
set.seed(3)
cv_ridge <- cv.glmnet(Xtr, ytr, alpha = 0, nfolds = 10, lambda = grid)
par(mfrow = c(1, 2)); plot(cv_ridge, main = "Ridge: error contra log λ"); plot(cv_ridge$glmnet.fit, xvar = "lambda"); par(mfrow = c(1, 1))
c(lambda_min = round(cv_ridge$lambda.min, 1), columnas_que_MCO_no_puede_estimar = sum(b_mco[-1] == 0))
guardar("Ridge todas las columnas", predict(cv_ridge, Xte, s = "lambda.min"))
resultados[resultados$modelo %in% c("MCO con todas las columnas", "Ridge todas las columnas"), ]

# Las columnas que MCO no puede estimar (combinación exacta de otras)
no_est <- colnames(Xtr)[b_mco[-1] == 0]
length(no_est)
no_est
# Para cada una, otras columnas idénticas a ella (si las hay)
sapply(no_est, function(v) {
  igual <- colnames(Xtr)[apply(Xtr, 2, function(z) all(z == Xtr[, v]))]
  paste(setdiff(igual, v), collapse = ", ")
})


# --- 9.2 Estabilidad de los coeficientes: las 7 variables de tamaño de PC1 ---

round(cor(train[, cand_tam]), 2)

Xs <- as.matrix(train[, cand_tam])
set.seed(5)
cv_r7 <- cv.glmnet(Xs, ys, alpha = 0, lambda = grid, nfolds = 10)
par(mfrow = c(1, 2)); plot(cv_r7, main = "Ridge, 7 variables de tamaño"); plot(cv_r7$glmnet.fit, xvar = "lambda"); par(mfrow = c(1, 1))
lam7 <- cv_r7$lambda.min

m7 <- lm(reformulate(cand_tam, "Sale_Price"), data = train)
round(cbind(MCO = coef(m7), ridge = as.numeric(coef(cv_r7, s = lam7))), 1)

set.seed(6)
sim <- replicate(100, {
  i <- sample(nrow(train), nrow(train) / 2)
  c(coef(lm(reformulate(cand_tam, "Sale_Price"), data = train[i, ]))[-1],
    as.numeric(coef(glmnet(Xs[i, ], ys[i], alpha = 0, lambda = lam7)))[-1])
})
k7 <- length(cand_tam)
data.frame(variable = cand_tam,
           sd_coef_MCO = round(apply(sim[1:k7, ], 1, sd), 1),
           sd_coef_ridge = round(apply(sim[k7 + 1:k7, ], 1, sd), 1),
           signo_cambia_MCO = apply(sim[1:k7, ], 1, function(z) mean(sign(z) != sign(median(z)))),
           row.names = NULL)
guardar("MCO 7 variables de tamaño", predict(m7, test))
guardar("Ridge 7 variables de tamaño", predict(cv_r7, as.matrix(test[, cand_tam]), s = lam7))


# ============================================================
# 10. LASSO

# --- 10.1 LASSO con todas las columnas ---

lasso_mod <- glmnet(Xtr, ytr, alpha = 1, lambda = grid)
plot(lasso_mod, xvar = "lambda")
set.seed(3)
cv_lasso <- cv.glmnet(Xtr, ytr, alpha = 1, nfolds = 10)
plot(cv_lasso, main = "LASSO: error contra log λ")
guardar("LASSO todas las columnas", predict(cv_lasso, Xte, s = "lambda.min"))
cf_l <- coef(cv_lasso, s = "lambda.min")[-1, 1]
c(lambda_min = round(cv_lasso$lambda.min), columnas = ncol(X), columnas_que_conserva = sum(cf_l != 0), columnas_en_cero = sum(cf_l == 0))

cf_l <- cf_l[cf_l != 0]
en_bloques <- grepl(paste0("^(", paste(c(vars_tam, "Edad", "Neighborhood", "Overall_Cond", "Fireplaces", "Kitchen_AbvGr"), collapse = "|"), ")"), names(cf_l))
c(conservadas_de_los_bloques = sum(en_bloques), conservadas_fuera_de_los_bloques = sum(!en_bloques))
top <- head(cf_l[!en_bloques][order(-abs(cf_l[!en_bloques]))], 15)
data.frame(columna = names(top), coeficiente = round(top),
           casas_con_esa_categoria = colSums(Xtr[, names(top), drop = FALSE] != 0), row.names = NULL)


# --- 10.2 MCO, ridge y LASSO comparados ---

modelos3 <- c("MCO con todas las columnas", "Ridge todas las columnas", "LASSO todas las columnas")
n_col <- data.frame(modelo = modelos3, columnas_usadas = c(sum(b_mco[-1] != 0), ncol(Xtr), sum(coef(cv_lasso, s = "lambda.min")[-1] != 0)))
merge(n_col, resultados, by = "modelo")

v6 <- c("Gr_Liv_Area", "First_Flr_SF", "Second_Flr_SF", "Garage_Cars", "Garage_Area", "Fireplaces")
round(cbind(MCO = b_mco[v6], Ridge = coef(cv_ridge, s = "lambda.min")[v6, 1], LASSO = coef(cv_lasso, s = "lambda.min")[v6, 1]), 1)


# ============================================================
# 11. Modelos lineales generalizados

# --- 11.1 Regresión logística: ¿qué distingue a las casas de lujo? ---

corte_lujo <- quantile(train$Sale_Price, 0.9)
train$Lujo <- as.integer(train$Sale_Price > corte_lujo); test$Lujo <- as.integer(test$Sale_Price > corte_lujo)
med_barrio <- tapply(train$Sale_Price, train$Neighborhood, median)
caros <- names(med_barrio)[med_barrio > 250000]
train$Barrio_caro <- as.integer(train$Neighborhood %in% caros); test$Barrio_caro <- as.integer(test$Neighborhood %in% caros)
c(umbral_lujo_USD = round(corte_lujo), proporcion_lujo = round(mean(train$Lujo), 3))
caros
table(lujo = train$Lujo, barrio_caro = train$Barrio_caro)

lux1 <- glm(Lujo ~ I(Gr_Liv_Area / 100) + Garage_Cars + I(First_Flr_SF / 100) + Full_Bath, family = binomial, data = train)
lux2 <- glm(Lujo ~ I(Gr_Liv_Area / 100) + Garage_Cars + I(First_Flr_SF / 100) + Full_Bath + Edad + Estado + Fireplaces + Barrio_caro,
            family = binomial, data = train)
cf <- summary(lux2)$coefficients
data.frame(coeficiente = round(cf[, 1], 3), error_estandar = round(cf[, 2], 3), p = signif(cf[, 4], 2),
           multiplica_posibilidades = round(exp(cf[, 1]), 2))

p_lux1 <- predict(lux1, test, type = "response")
p_lux  <- predict(lux2, test, type = "response")
head(round(p_lux, 3))   # probabilidad de ser de lujo de las primeras casas de prueba

matriz <- function(p) table(real = factor(test$Lujo, 0:1, c("normal", "lujo")),
                            predicha = factor(as.integer(p > 0.5), 0:1, c("normal", "lujo")))
m1 <- matriz(p_lux1); m2 <- matriz(p_lux)
cat("Solo tamaño\n"); print(m1); cat("\nCompleto\n"); print(m2)

resumen <- function(mc) round(c(aciertos = sum(diag(mc)) / sum(mc), lujo_detectadas = mc[2, 2] / sum(mc[2, ]),
                               normales_correctas = mc[1, 1] / sum(mc[1, ])), 3)
rbind(siempre_normal = c(aciertos = round(1 - mean(test$Lujo), 3), lujo_detectadas = 0, normales_correctas = 1),
      solo_tamano = resumen(m1), completo = resumen(m2))

# Casas de lujo de prueba que el modelo no detecta (umbral 0.5) y su calidad general (de la versión cruda)
cal_raw <- rc("Overall Qual")
cal_test <- cal_raw[as.integer(rownames(test))]
no_det <- which(test$Lujo == 1 & p_lux <= 0.5); si_det <- which(test$Lujo == 1 & p_lux > 0.5)
data.frame(casa = rownames(test)[no_det], precio = test$Sale_Price[no_det], prob_lujo = round(p_lux[no_det], 2),
           area = test$Gr_Liv_Area[no_det], barrio = test$Neighborhood[no_det], edad = test$Edad[no_det],
           estado = test$Estado[no_det], calidad = cal_test[no_det], row.names = NULL)
round(c(calidad_media_lujo_detectadas = mean(cal_test[si_det]), calidad_media_lujo_no_detectadas = mean(cal_test[no_det]),
        calidad_media_casas_normales = mean(cal_test[test$Lujo == 0])), 1)


# --- 11.2 Regresión de Poisson: el precio en 9 categorías ---

ancho <- 62000
a_categoria <- function(precio) pmin(pmax(floor(precio / ancho), 0), 8)
train$Cat <- a_categoria(train$Sale_Price); test$Cat <- a_categoria(test$Sale_Price)
limites <- ancho * (0:8) / 1000
data.frame(categoria = 0:8, rango_miles_USD = paste0(limites, " a ", c(limites[-1], "más")),
           casas_entrenamiento = as.vector(table(factor(train$Cat, 0:8))),
           casas_prueba = as.vector(table(factor(test$Cat, 0:8))))
c(media = round(mean(train$Cat), 2), varianza = round(var(train$Cat), 2))

x_tam  <- c("I(Gr_Liv_Area / 100)", "Garage_Cars", "I(First_Flr_SF / 100)", "Full_Bath")
x_todo <- c(x_tam, f_edad, "Neighborhood", "Estado", "Fireplaces", "Kitchen_AbvGr")   # mismas variables que el bloque 4
poi1 <- glm(reformulate(x_tam, "Cat"), family = poisson, data = train)
poi2 <- glm(reformulate(x_todo, "Cat"), family = poisson, data = train)
c(AIC_solo_tamano = round(AIC(poi1)), AIC_completo = round(AIC(poi2)))

cf <- summary(poi2)$coefficients
filas <- !grepl("^Neighborhood|Intercept|Edad", rownames(cf))
data.frame(coeficiente = round(cf[filas, 1], 4), error_estandar = round(cf[filas, 2], 4), p = signif(cf[filas, 4], 2),
           multiplica_categoria_esperada = round(exp(cf[filas, 1]), 3))
round(range(exp(cf[grepl("^Neighborhood", rownames(cf)), 1])), 2)   # rango de los barrios frente a North_Ames

# Categoría predicha: la más cercana a la categoría esperada
a_cat_pred <- function(m) pmin(round(predict(m, test, type = "response")), 8)
evalua_cat <- function(pc) round(c(categoria_exacta = mean(pc == test$Cat), error_max_una = mean(abs(pc - test$Cat) <= 1)), 3)
cat_poi <- a_cat_pred(poi2)
moda <- as.integer(names(which.max(table(train$Cat))))
rbind(siempre_la_mas_comun = evalua_cat(rep(moda, nrow(test))),
      poisson_solo_tamano  = evalua_cat(a_cat_pred(poi1)),
      poisson_completo     = evalua_cat(cat_poi),
      bloque4_y_luego_cortar = evalua_cat(a_categoria(predict(b4, test))))
table(real = factor(test$Cat, 0:8), predicha = factor(cat_poi, 0:8))


# ============================================================
# 12. Errores en prueba de los modelos del precio

res <- resultados[order(resultados$RMSE), ]; rownames(res) <- NULL
res

p_b4 <- predict(b4, test); p_la <- as.numeric(predict(cv_lasso, Xte, s = "lambda.min"))
par(mfrow = c(1, 2))
for (k in 1:2) {
  p <- list(p_b4, p_la)[[k]]
  plot(test$Sale_Price / 1000, p / 1000, pch = 16, cex = .5, col = rgb(0, 0, 1, .4), xlab = "Precio real (miles USD)",
       ylab = "Precio predicho (miles USD)", main = c("Bloque 4", "LASSO, 271 columnas")[k], asp = 1)
  abline(0, 1, col = "red", lwd = 2)
}
par(mfrow = c(1, 1))

sessionInfo()   # versión de R y de los paquetes, para el README

