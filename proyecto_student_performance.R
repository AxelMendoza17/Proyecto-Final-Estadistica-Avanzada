### Proyecto final - Estadistica Avanzada: que explica la calificacion final (Student Performance)
### Godinez Pina Grisel y Mendoza Cruz Axel Ademar - ESCOM-IPN, grupo 6AM1
### Version en script del notebook Proyecto_Student_Performance.ipynb (mismo codigo).
### Uso, desde la carpeta raiz del repositorio:  Rscript proyecto_student_performance.R
### Las graficas se guardan en graficas.pdf (una pagina por grafica).

pdf("graficas.pdf", width = 10, height = 6)

library(glmnet) ### Ridge, Lasso
library(leaps)  ### regsubsets
library(boot)   ### cv.glm
library(repr)

options(repr.plot.width=12, repr.plot.height=6)


### ============================================================
### 1. Carga y limpieza de datos
### ============================================================
### el archivo usa ';' como separador
ruta <- "data/student-por.csv"
por <- read.csv(ruta, sep = ";", stringsAsFactors = TRUE)

dim(por)
head(por)
sum(is.na(por)) ### no hay datos faltantes


### ============================================================
### Alumnos con calificación final igual a 0
### ============================================================
sum(por$G3 == 0) ### alumnos con calificacion final 0
por[por$G3 == 0, c("G1", "G2", "G3")]

datos <- subset(por, G3 > 0) ### quitar alumnos con G3 = 0
datos$G1 <- NULL ### quitar calificaciones de periodos previos
datos$G2 <- NULL

dim(datos)

par(mfrow = c(1, 2))
hist(por$G3, breaks = 20, col = "gray", main = "G3 original", xlab = "G3")
hist(datos$G3, breaks = 20, col = "steelblue", main = "G3 sin ceros", xlab = "G3")

summary(datos$G3)


### ============================================================
### 2. Exploración de datos
### ============================================================
num <- sapply(datos, is.numeric) ### variables numericas
cor.G3 <- sort(cor(datos[, num])[, "G3"])
round(cor.G3, 2)

par(mfrow = c(1, 1), mar = c(5, 8, 3, 2))
barplot(cor.G3[names(cor.G3) != "G3"], horiz = TRUE, las = 1, col = "steelblue",
        main = "Correlacion de cada variable numerica con G3")
abline(v = 0)
par(mar = c(5, 4, 4, 2))

par(mfrow = c(1, 3))
boxplot(G3 ~ failures, data = datos, col = "gray", main = "G3 vs reprobadas previas")
boxplot(G3 ~ higher, data = datos, col = "gray", main = "G3 vs quiere estudiar universidad")
boxplot(G3 ~ studytime, data = datos, col = "gray", main = "G3 vs tiempo de estudio")


### ============================================================
### 3. Análisis de Componentes Principales (PCA)
### ============================================================
X.num <- datos[, num]
X.num$G3 <- NULL
names(X.num)

round(cor(X.num), 2)

pca <- prcomp(X.num, scale = TRUE)
summary(pca)

par(mfrow = c(1, 2))
plot(pca$sdev^2, xlab = "Componente", ylab = "Varianza", type = "b",
     main = "Diagrama de sedimentacion (scree)")
abline(h = 1, lty = 2, col = "red") ### criterio de Kaiser: eigenvalor > 1

plot(cumsum(pca$sdev^2) / sum(pca$sdev^2), type = "b", ylim = c(0, 1),
     xlab = "Componente", ylab = "Proporcion acumulada", main = "Varianza explicada acumulada")
abline(h = 0.8, lty = 2, col = "red")

round(pca$rotation[, 1:4], 2) ### cargas (loadings) de las primeras 4 componentes

options(repr.plot.width=10, repr.plot.height=10)
par(mfrow = c(1, 1))
biplot(pca, cex = c(0.4, 1), col = c("gray", "red"))
options(repr.plot.width=12, repr.plot.height=6)

round(cor(datos$G3, pca$x[, 1:5]), 2)

par(mfrow = c(1, 2))
plot(pca$x[, 1], datos$G3, xlab = "PC1", ylab = "G3", col = "steelblue")
plot(pca$x[, 2], datos$G3, xlab = "PC2", ylab = "G3", col = "steelblue")


### ============================================================
### 4. Regresión lineal múltiple
### ============================================================
lm.full <- lm(G3 ~ ., data = datos)
summary(lm.full)

summary(lm.full)$r.squared     ### R^2
summary(lm.full)$adj.r.squared ### R^2 ajustado
summary(lm.full)$sigma         ### RSE

### predictores significativos al 5%
coefs <- summary(lm.full)$coefficients
round(coefs[coefs[, 4] < 0.05, ], 3)

par(mfrow = c(2, 2))
plot(lm.full) ### graficas de diagnostico

bp.fit <- lm(resid(lm.full)^2 ~ ., data = datos[, names(datos) != "G3"])
bp.stat <- nrow(datos) * summary(bp.fit)$r.squared
bp.df <- length(coef(lm.full)) - 1
bp.p <- 1 - pchisq(bp.stat, bp.df)
c(estadistico = bp.stat, gl = bp.df, p.valor = bp.p)


### ============================================================
### 4.2 Variable dummy y término de interacción
### ============================================================
lm.dummy <- lm(G3 ~ failures + higher, data = datos) ### dummy: rectas paralelas
summary(lm.dummy)

lm.inter <- lm(G3 ~ failures * higher, data = datos) ### interaccion: pendientes distintas
summary(lm.inter)

anova(lm.dummy, lm.inter) ### ¿mejora significativamente la interaccion?

b <- coef(lm.inter)
par(mfrow = c(1, 1))
plot(jitter(datos$failures, 0.5), datos$G3, col = ifelse(datos$higher == "yes", "blue", "red"),
     xlab = "failures (materias reprobadas previas)", ylab = "G3")
abline(b[1], b[2], lwd = 3, col = "red")                    ### higher = no
abline(b[1] + b[3], b[2] + b[4], lwd = 3, col = "blue")     ### higher = yes

legend("topright", legend = c("higher = yes", "higher = no"),
       col = c("blue", "red"), lty = 1, cex = 1.2)


### ============================================================
### 5. Relación no lineal: G3 vs faltas (absences)
### ============================================================
lm.lin  <- lm(G3 ~ absences, data = datos)
lm.quad <- lm(G3 ~ absences + I(absences^2), data = datos)
summary(lm.quad)

anova(lm.lin, lm.quad)

set.seed(17)

cv.loo   <- rep(0, 6)
cv.kfold <- rep(0, 6)

for (i in 1:6) {
  glm.fit <- glm(G3 ~ poly(absences, i), data = datos)
  cv.loo[i]   <- cv.glm(datos, glm.fit)$delta[1]         ### LOO
  cv.kfold[i] <- cv.glm(datos, glm.fit, K = 10)$delta[1] ### 10-fold
}

### alternativa: transformacion logaritmica
glm.log <- glm(G3 ~ log(absences + 1), data = datos)
cv.log <- cv.glm(datos, glm.log)$delta[1]

round(data.frame(grado = 1:6, LOO = cv.loo, kfold10 = cv.kfold), 3)
cv.log

par(mfrow = c(1, 2))
plot(cv.loo, type = "b", col = "blue", xlab = "Grado del polinomio", ylab = "MSE de CV",
     ylim = range(c(cv.loo, cv.kfold, cv.log)))
lines(cv.kfold, type = "b", col = "red")
abline(h = cv.log, lty = 2, col = "darkgreen")
legend("topleft", legend = c("LOO", "10-fold", "log(absences+1)"),
       col = c("blue", "red", "darkgreen"), lty = c(1, 1, 2))

x <- seq(min(datos$absences), max(datos$absences), by = 0.1)
plot(jitter(datos$absences), datos$G3, col = "gray", xlab = "absences", ylab = "G3")
abline(lm.lin, lwd = 3, col = "red")
lines(x, predict(lm.quad, data.frame(absences = x)), lwd = 3, col = "blue")
lines(x, predict(lm(G3 ~ log(absences + 1), data = datos), data.frame(absences = x)), lwd = 3, col = "darkgreen")
legend("topright", legend = c("lineal", "cuadratico", "log"),
       col = c("red", "blue", "darkgreen"), lty = 1)


### ============================================================
### 6. Selección de variables
### ============================================================
p <- ncol(model.matrix(G3 ~ ., datos)) - 1 ### numero de predictores con dummies
p

regfit.fwd <- regsubsets(G3 ~ ., data = datos, nvmax = p, method = "forward")
regfit.bwd <- regsubsets(G3 ~ ., data = datos, nvmax = p, method = "backward")
fwd.summary <- summary(regfit.fwd)

which.max(fwd.summary$adjr2)
which.min(fwd.summary$cp)
which.min(fwd.summary$bic)

par(mfrow = c(1, 3))
plot(fwd.summary$adjr2, xlab = "N° de variables", ylab = "R2 ajustado", type = "l")
points(which.max(fwd.summary$adjr2), max(fwd.summary$adjr2), col = "red", cex = 2, pch = 20)
plot(fwd.summary$cp, xlab = "N° de variables", ylab = "Cp", type = "l")
points(which.min(fwd.summary$cp), min(fwd.summary$cp), col = "red", cex = 2, pch = 20)
plot(fwd.summary$bic, xlab = "N° de variables", ylab = "BIC", type = "l")
points(which.min(fwd.summary$bic), min(fwd.summary$bic), col = "red", cex = 2, pch = 20)

### validacion cruzada 10-fold para elegir el numero de variables
k <- 10
n <- nrow(datos)
set.seed(1)
folds <- sample(rep(1:k, length = n))
cv.errors <- matrix(NA, k, p, dimnames = list(NULL, paste(1:p)))

for (j in 1:k) {
  best.fit <- regsubsets(G3 ~ ., data = datos[folds != j, ], nvmax = p, method = "forward")
  test.mat <- model.matrix(G3 ~ ., data = datos[folds == j, ])
  for (i in 1:p) {
    coefi <- coef(best.fit, id = i)
    pred <- test.mat[, names(coefi)] %*% coefi
    cv.errors[j, i] <- mean((datos$G3[folds == j] - pred)^2) ### MSE
  }
}

mean.cv.errors <- apply(cv.errors, 2, mean)
n.best <- which.min(mean.cv.errors)
n.best

par(mfrow = c(1, 1))
plot(mean.cv.errors, type = "b", xlab = "N° de variables", ylab = "MSE de CV")
points(n.best, mean.cv.errors[n.best], col = "red", cex = 2, pch = 20)

coef(regfit.fwd, n.best) ### modelo elegido por CV (seleccion delantera)
coef(regfit.bwd, n.best) ### mismo tamaño con eliminacion posterior

n.bic <- which.min(fwd.summary$bic)
coef(regfit.fwd, n.bic) ### modelo parsimonioso elegido por BIC


### ============================================================
### 7. Regularización: Ridge, Lasso y Lasso adaptativo
### ============================================================
x <- model.matrix(G3 ~ ., datos)[, -1] ### matriz de datos con variables cualitativas numericas
y <- datos$G3

set.seed(1)
train <- sample(1:nrow(x), nrow(x) / 2)
test <- (-train)
y.test <- y[test]

grid <- 10^seq(10, -2, length = 100) ### rango de lambda


### ============================================================
### 7.1 Ridge
### ============================================================
ridge.mod <- glmnet(x[train, ], y[train], alpha = 0, lambda = grid)

set.seed(1)
cv.ridge <- cv.glmnet(x[train, ], y[train], alpha = 0)
bestlam.ridge <- cv.ridge$lambda.min
bestlam.ridge

par(mfrow = c(1, 2))
plot(cv.ridge)
plot(cv.ridge$glmnet.fit, xvar = "lambda")

ridge.pred <- predict(ridge.mod, s = bestlam.ridge, newx = x[test, ])
mse.ridge <- mean((ridge.pred - y.test)^2)
mse.ridge


### ============================================================
### 7.2 Lasso
### ============================================================
lasso.mod <- glmnet(x[train, ], y[train], alpha = 1, lambda = grid)

set.seed(1)
cv.lasso <- cv.glmnet(x[train, ], y[train], alpha = 1)
bestlam.lasso <- cv.lasso$lambda.min
bestlam.lasso

par(mfrow = c(1, 2))
plot(cv.lasso)
plot(cv.lasso$glmnet.fit, xvar = "lambda")

lasso.pred <- predict(lasso.mod, s = bestlam.lasso, newx = x[test, ])
mse.lasso <- mean((lasso.pred - y.test)^2)
mse.lasso

bestlam.1se <- cv.lasso$lambda.1se
bestlam.1se

sum(coef(cv.lasso, s = "lambda.min")[-1] != 0) ### variables con lambda.min
sum(coef(cv.lasso, s = "lambda.1se")[-1] != 0) ### variables con lambda.1se

lasso1se.pred <- predict(cv.lasso, s = "lambda.1se", newx = x[test, ])
mse.lasso1se <- mean((lasso1se.pred - y.test)^2)
mse.lasso1se


### ============================================================
### 7.3 Lasso adaptativo
### ============================================================
ridge.coef <- as.numeric(coef(cv.ridge, s = bestlam.ridge))[-1] ### quitar intercepto
pesos <- 1 / abs(ridge.coef)

set.seed(1)
cv.alasso <- cv.glmnet(x[train, ], y[train], alpha = 1, penalty.factor = pesos,
                       type.measure = "mse", nfolds = 10)
bestlam.alasso <- cv.alasso$lambda.min

par(mfrow = c(1, 2))
plot(cv.alasso)
plot(cv.alasso$glmnet.fit, xvar = "lambda")

alasso.pred <- predict(cv.alasso, s = bestlam.alasso, newx = x[test, ])
mse.alasso <- mean((alasso.pred - y.test)^2)
mse.alasso


### ============================================================
### 8. Comparación de modelos
### ============================================================
datos.train <- datos[train, ]
datos.test  <- datos[test, ]

mse <- function(pred) mean((pred - y.test)^2)

### modelo nulo: predecir siempre la media
mse.nulo <- mse(mean(y[train]))

### regresion multiple completa
mse.full <- mse(predict(lm(G3 ~ ., data = datos.train), datos.test))

### interaccion failures * higher
mse.inter <- mse(predict(lm(G3 ~ failures * higher, data = datos.train), datos.test))

### seleccion delantera con el numero de variables elegido por CV
fwd.train <- regsubsets(G3 ~ ., data = datos.train, nvmax = p, method = "forward")
coefi <- coef(fwd.train, id = n.best)
mse.fwd <- mse(model.matrix(G3 ~ ., datos.test)[, names(coefi)] %*% coefi)

### seleccion delantera con el numero de variables elegido por BIC
coefi.bic <- coef(fwd.train, id = n.bic)
mse.bic <- mse(model.matrix(G3 ~ ., datos.test)[, names(coefi.bic)] %*% coefi.bic)

resultados <- data.frame(
  modelo = c("Nulo (media)", "Interaccion failures*higher", "Regresion multiple completa",
             paste0("Sel. delantera CV (", n.best, " vars)"), paste0("Sel. delantera BIC (", n.bic, " vars)"),
             "Ridge", "Lasso (lambda.min)", "Lasso (lambda.1se)", "Lasso adaptativo"),
  MSE.prueba = c(mse.nulo, mse.inter, mse.full, mse.fwd, mse.bic,
                 mse.ridge, mse.lasso, mse.lasso1se, mse.alasso))
resultados$RMSE <- sqrt(resultados$MSE.prueba)
resultados$R2.prueba <- 1 - resultados$MSE.prueba / mse.nulo
resultados[, -1] <- round(resultados[, -1], 3)
resultados[order(resultados$MSE.prueba), ]

par(mfrow = c(1, 1), mar = c(5, 16, 3, 2))
r <- resultados[order(resultados$MSE.prueba, decreasing = TRUE), ]
barplot(r$MSE.prueba, names.arg = r$modelo, horiz = TRUE, las = 1, col = "steelblue",
        xlab = "MSE de prueba", main = "Comparacion de modelos")
par(mar = c(5, 4, 4, 2))


### ============================================================
### Variables que sobreviven
### ============================================================
lasso.all <- glmnet(x, y, alpha = 1, lambda = grid)
lasso.coef    <- predict(lasso.all, type = "coefficients", s = bestlam.lasso)[, 1]
lasso1se.coef <- predict(lasso.all, type = "coefficients", s = bestlam.1se)[, 1]

alasso.all <- glmnet(x, y, alpha = 1, penalty.factor = pesos)
alasso.coef <- predict(alasso.all, type = "coefficients", s = bestlam.alasso)[, 1]

bic.coef <- coef(regfit.fwd, n.bic)

tabla <- data.frame(Lasso.min = round(lasso.coef, 3), Lasso.1se = round(lasso1se.coef, 3),
                    Lasso.adaptativo = round(alasso.coef, 3))
tabla$BIC <- names(lasso.coef) %in% names(bic.coef) ### ¿la eligio la seleccion por BIC?
tabla[tabla$Lasso.1se != 0 | tabla$BIC, ] ### variables del modelo simple de Lasso o de BIC

cat("Variables distintas de cero - Lasso min:", sum(lasso.coef[-1] != 0),
    "| Lasso 1se:", sum(lasso1se.coef[-1] != 0),
    "| Lasso adaptativo:", sum(alasso.coef[-1] != 0),
    "| BIC:", n.bic, "\n")


### ============================================================
### 9. Modelos lineales generalizados: regresión logística y de Poisson
### ============================================================
dat.log <- datos
dat.log$aprobado <- factor(ifelse(dat.log$G3 >= 10, "Si", "No"), levels = c("No", "Si"))
dat.log$G3 <- NULL ### G3 define la respuesta, no puede ser predictor

table(dat.log$aprobado)
contrasts(dat.log$aprobado) ### "Si" es la clase que modela la probabilidad

aprobado.test <- dat.log$aprobado[test]
mean(aprobado.test == "Si") ### exactitud de la regla trivial: predecir siempre "Si"

### modelo con todos los predictores, ajustado solo con el set de entrenamiento
log.full <- glm(aprobado ~ ., data = dat.log, family = binomial, subset = train)
coefs <- summary(log.full)$coef
round(coefs[coefs[, 4] < 0.05, ], 3) ### coeficientes significativos al 5%

### matriz de confusion en los datos de prueba, con umbral 0.5
log.probs <- predict(log.full, dat.log[test, ], type = "response")
log.pred <- rep("No", length(log.probs))
log.pred[log.probs > .5] <- "Si"
table(log.pred, aprobado.test)
mean(log.pred == aprobado.test)

log.red <- glm(aprobado ~ failures + higher + schoolsup + school + studytime + Medu +
                 Dalc + absences + age + health,
               data = dat.log, family = binomial, subset = train)
round(summary(log.red)$coef, 3)
round(exp(coef(log.red)), 3) ### razones de momios (odds ratios)

red.probs <- predict(log.red, dat.log[test, ], type = "response")
red.pred <- rep("No", length(red.probs))
red.pred[red.probs > .5] <- "Si"
table(red.pred, aprobado.test)
mean(red.pred == aprobado.test)

umbrales <- c(.5, .7, .8, .9)
res.umbral <- t(sapply(umbrales, function(u) {
  pred <- ifelse(red.probs > u, "Si", "No")
  c(umbral = u,
    exactitud = mean(pred == aprobado.test),
    alumnos.marcados = sum(pred == "No"),
    reprobados.detectados = sum(pred == "No" & aprobado.test == "No") / sum(aprobado.test == "No"))
}))
round(res.umbral, 3)

par(mfrow = c(1, 1))
boxplot(red.probs ~ aprobado.test, col = c("tomato", "steelblue"),
        xlab = "Resultado real", ylab = "Probabilidad estimada de aprobar",
        main = "Modelo logistico reducido (datos de prueba)")


### ============================================================
### 9.2 Regresión de Poisson: número de faltas
### ============================================================
dat.pois <- datos
dat.pois$G3 <- NULL

par(mfrow = c(1, 2))
hist(datos$absences, breaks = 30, col = "steelblue", main = "Faltas", xlab = "absences")
plot(table(datos$absences)[1:16], xlab = "absences (0 a 15)", ylab = "Alumnos")

mean(datos$absences) ### media
var(datos$absences)  ### varianza: Poisson supone que es igual a la media

mod.lm.abs <- lm(absences ~ ., data = dat.pois, subset = train)
mod.pois <- glm(absences ~ ., data = dat.pois, family = poisson, subset = train)
summary(mod.pois)

### sobredispersion: la razon deberia ser cercana a 1 si Poisson es adecuada
dispersion <- sum(resid(mod.pois, type = "pearson")^2) / mod.pois$df.residual
dispersion

### quasi-Poisson: mismos coeficientes, errores estandar corregidos por la dispersion
mod.qpois <- glm(absences ~ ., data = dat.pois, family = quasipoisson, subset = train)
p.pois  <- summary(mod.pois)$coef[-1, 4]
p.qpois <- summary(mod.qpois)$coef[-1, 4]
cat("Coeficientes significativos al 5% - Poisson:", sum(p.pois < .05),
    "| quasi-Poisson:", sum(p.qpois < .05), "\n")
round(exp(coef(mod.qpois))[names(p.qpois)[p.qpois < .05]], 3) ### cambio multiplicativo en las faltas

### prediccion en prueba (type = "response" aplica la exponencial)
pred.lm   <- predict(mod.lm.abs, dat.pois[test, ])
pred.pois <- predict(mod.pois, dat.pois[test, ], type = "response")
abs.test  <- dat.pois$absences[test]

c(nulo    = mean((abs.test - mean(dat.pois$absences[train]))^2),
  lineal  = mean((abs.test - pred.lm)^2),
  poisson = mean((abs.test - pred.pois)^2))

par(mfrow = c(1, 1))
plot(pred.lm, pred.pois, xlab = "Prediccion lineal", ylab = "Prediccion Poisson")
abline(0, 1, col = 2, lwd = 3)


### ============================================================
### 10. Conclusiones
### ============================================================
dev.off()
