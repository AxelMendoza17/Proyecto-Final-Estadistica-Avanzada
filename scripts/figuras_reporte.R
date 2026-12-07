# Genera las figuras del reporte (reporte/figuras/*.pdf) y cifras auxiliares.
# Ejecutar desde la raíz del repositorio: Rscript scripts/figuras_reporte.R
suppressMessages({library(glmnet); library(leaps)})
por <- read.csv("data/student-por.csv", sep=";", stringsAsFactors=TRUE)
datos <- subset(por, G3 > 0); datos$G1 <- NULL; datos$G2 <- NULL
R <- function(f) read.csv(file.path("resultados", f), stringsAsFactors = FALSE)
dir.create("reporte/figuras", showWarnings = FALSE, recursive = TRUE)
AZ <- "#257de0"; NA_ <- "#f47230"; AQ <- "#00b894"; GR <- "#8a8f98"; TX <- "#33363b"
fig <- function(nombre, w = 7, h = 3.4, expr) {
  cairo_pdf(file.path("reporte/figuras", paste0(nombre, ".pdf")), width = w, height = h, family = "sans")
  par(mar = c(4, 4.2, 1.6, 1), mgp = c(2.4, 0.7, 0), las = 1, cex = 0.85, col.axis = TX, col.lab = TX,
      fg = GR, bty = "n", tcl = -0.25)
  expr; invisible(dev.off())
}
grilla <- function(y) abline(h = y, col = "#e3e6ea", lwd = 0.8)

# 1. Distribución de G3 y G3 por materias reprobadas
fig("g3_distribucion", 7, 3.2, {
  par(mfrow = c(1, 2))
  hh <- hist(por$G3, breaks = seq(-0.5, 19.5, 1), plot = FALSE)
  cols <- ifelse(hh$mids == 0, NA_, AZ)
  plot(NULL, xlim = c(-0.5, 19.5), ylim = c(0, max(hh$counts) * 1.08), xlab = "G3 (calificación final)", ylab = "Alumnos", main = "")
  grilla(pretty(c(0, max(hh$counts))))
  rect(hh$breaks[-21] + 0.08, 0, hh$breaks[-1] - 0.08, hh$counts, col = cols, border = NA)
  text(0.6, 62, "G3 = 0:\n15 alumnos\n(se excluyen)", col = TX, cex = 0.75, adj = 0)
  boxplot(G3 ~ pmin(failures, 3), data = datos, col = "#cfe2f8", border = AZ, lwd = 0.9, outcol = AZ,
          names = c("0", "1", "2", "3+"), xlab = "Materias reprobadas (failures)", ylab = "G3", frame = FALSE)
})

# 2. Correlaciones con G3
cg <- R("correlaciones_g3.csv"); cg <- cg[order(cg$r), ]
fig("correlaciones", 7, 3.6, {
  par(mar = c(3.6, 6.5, 1, 1))
  b <- barplot(cg$r, horiz = TRUE, names.arg = cg$variable, col = ifelse(cg$r > 0, AZ, NA_), border = NA,
               xlim = c(-0.45, 0.35), xlab = "Correlación de Pearson con G3", axes = FALSE, cex.names = 0.85)
  axis(1); abline(v = 0, col = GR)
  text(cg$r + ifelse(cg$r > 0, 0.03, -0.03), b, sprintf("%.2f", cg$r), cex = 0.72, col = TX)
})

# 3. PCA: sedimentación y cargas
pv <- R("pca_varianza.csv"); pc <- R("pca_cargas.csv")
fig("pca", 7.2, 3.4, {
  par(mfrow = c(1, 2))
  plot(1:13, pv$prop_varianza, type = "b", pch = 19, col = AZ, lwd = 2, ylim = c(0, 1), xlab = "Componente", ylab = "Proporción de varianza", xaxt = "n")
  axis(1, at = 1:13); grilla(seq(0, 1, 0.2))
  lines(1:13, pv$acumulada, type = "b", pch = 15, col = NA_, lwd = 2)
  abline(h = 0.8, lty = 2, col = GR)
  legend("right", c("Individual", "Acumulada"), col = c(AZ, NA_), pch = c(19, 15), lwd = 2, bty = "n", cex = 0.85)
  plot(pc$PC1, pc$PC2, pch = 19, col = AZ, xlim = c(-0.7, 0.45), ylim = c(-0.35, 0.65), xlab = "Carga en PC1 (17.3 %)", ylab = "Carga en PC2 (14.4 %)")
  abline(h = 0, v = 0, col = "#e3e6ea")
  pos <- c(age=2, Medu=4, Fedu=2, traveltime=1, studytime=3, failures=2, famrel=1, freetime=2, goout=3, Dalc=2, Walc=2, health=4, absences=1)
  text(pc$PC1, pc$PC2, pc$variable, pos = pos[pc$variable], cex = 0.72, col = TX, offset = 0.35)
})

# 4. Interacción failures x higher
it <- R("interaccion.csv")
fig("interaccion", 5.6, 3.4, {
  par(mar = c(4, 4.2, 1, 7.5), xpd = NA)
  plot(NULL, xlim = c(0, 3), ylim = c(6.5, 13.5), xlab = "Materias reprobadas (failures)", ylab = "G3", xaxt = "n")
  axis(1, at = 0:3); par(xpd = FALSE); grilla(seq(7, 13, 1)); par(xpd = NA)
  for (g in c("yes", "no")) {
    s <- it[it$higher == g, ]; cl <- if (g == "yes") AZ else NA_
    lines(s$failures, s$pred, col = cl, lwd = 2)
    points(s$failures, s$media_obs, pch = 21, bg = "white", col = cl, cex = 0.5 + sqrt(s$n) / 12, lwd = 1.5)
  }
  text(3.08, it$pred[it$higher == "yes" & it$failures == 3] - 0.3, "Quiere ir a la\nuniversidad (yes)", adj = 0, col = TX, cex = 0.78)
  text(3.08, it$pred[it$higher == "no" & it$failures == 3] + 0.5, "No quiere (no)", adj = 0, col = TX, cex = 0.78)
})

# 5. CV de absences
ca <- R("cv_absences.csv")
fig("absences_cv", 5.6, 3.2, {
  par(mar = c(4, 4.2, 1, 7.5), xpd = FALSE)
  plot(ca$grado, ca$LOO, type = "b", pch = 19, col = AZ, lwd = 2, ylim = c(6.9, 7.65), xlab = "Grado del polinomio en absences", ylab = "MSE de validación cruzada")
  grilla(seq(6.9, 7.6, 0.1))
  lines(ca$grado, ca$kfold10, type = "b", pch = 15, col = NA_, lwd = 2)
  abline(h = ca$log_LOO[1], lty = 2, col = AQ, lwd = 2)
  par(xpd = NA)
  text(6.25, ca$LOO[6], "LOO", adj = 0, cex = 0.8, col = AZ); text(6.25, ca$kfold10[6] + 0.03, "10-fold", adj = 0, cex = 0.8, col = NA_)
  text(6.25, ca$log_LOO[1] - 0.04, "log(absences+1)", adj = 0, cex = 0.8, col = AQ)
})

# 6. Selección de variables
sv <- R("seleccion_variables.csv")
fig("seleccion", 7.2, 3.3, {
  par(mfrow = c(1, 2))
  plot(sv$n_variables, sv$cv_mse, type = "l", col = AZ, lwd = 2, xlab = "Número de variables", ylab = "MSE de CV (10-fold)")
  grilla(pretty(sv$cv_mse)); i <- which.min(sv$cv_mse); points(i, sv$cv_mse[i], pch = 19, col = NA_, cex = 1.3)
  text(i, sv$cv_mse[i] + 0.35, paste0("mínimo: ", i), col = TX, cex = 0.8)
  plot(sv$n_variables, sv$bic, type = "l", col = AZ, lwd = 2, xlab = "Número de variables", ylab = "BIC")
  grilla(pretty(sv$bic)); j <- which.min(sv$bic); points(j, sv$bic[j], pch = 19, col = NA_, cex = 1.3)
  text(j + 2, sv$bic[j] + 6, paste0("mínimo: ", j), col = TX, cex = 0.8, adj = 0)
})

# 7. Lasso: CV y trayectorias (mismo split que el notebook)
x <- model.matrix(G3 ~ ., datos)[, -1]; y <- datos$G3
set.seed(1); train <- sample(1:nrow(x), nrow(x) / 2)
set.seed(1); cvr <- cv.glmnet(x[train, ], y[train], alpha = 0)
set.seed(1); cvl <- cv.glmnet(x[train, ], y[train], alpha = 1)
fig("lasso", 7.6, 3.4, {
  layout(matrix(1:2, 1), widths = c(1, 1.3))
  ll <- log(cvl$lambda)
  plot(ll, cvl$cvm, type = "n", ylim = range(c(cvl$cvlo, cvl$cvup)), xlab = expression(log(lambda)), ylab = "MSE de CV (10-fold)")
  polygon(c(ll, rev(ll)), c(cvl$cvlo, rev(cvl$cvup)), col = "#e5effb", border = NA)
  lines(ll, cvl$cvm, col = AZ, lwd = 2)
  abline(v = log(c(cvl$lambda.min, cvl$lambda.1se)), lty = 2, col = c(NA_, AQ), lwd = 1.5)
  legend("topleft", c("λ min", "λ 1se"), lty = 2, col = c(NA_, AQ), lwd = 1.5, bty = "n", cex = 0.8)
  fit <- cvl$glmnet.fit; B <- as.matrix(fit$beta); lf <- log(fit$lambda)
  par(mar = c(4, 4.2, 1.6, 8))
  plot(NULL, xlim = range(lf), ylim = range(B), xlab = expression(log(lambda)), ylab = "Coeficiente")
  abline(h = 0, col = "#e3e6ea")
  dest <- c("higheryes", "failures", "schoolsupyes", "Fjobteacher", "schoolMS")
  for (v in rownames(B)) if (!v %in% dest) lines(lf, B[v, ], col = "#c9cdd3", lwd = 0.8)
  cl <- c(AZ, NA_, AQ, "#7b5cd6", "#ec4647")
  for (k in seq_along(dest)) lines(lf, B[dest[k], ], col = cl[k], lwd = 2)
  abline(v = log(cvl$lambda.1se), lty = 2, col = AQ, lwd = 1.5)
  legend(par("usr")[2] + 0.2, par("usr")[4], dest, col = cl, lwd = 2, bty = "n", cex = 0.72, xpd = NA)
})

# 8. Comparación de modelos
cm <- R("comparacion_modelos.csv"); cm <- cm[order(-cm$mse_prueba), ]
fig("comparacion", 7, 3.6, {
  par(mar = c(3.8, 13, 1, 2.5))
  cl <- ifelse(cm$familia == "Regularización", AZ, ifelse(cm$familia == "Selección", AQ, ifelse(cm$familia == "Referencia", GR, NA_)))
  b <- barplot(cm$mse_prueba, horiz = TRUE, names.arg = cm$modelo, col = cl, border = NA, xlim = c(0, 8), xlab = "MSE en el conjunto de prueba (317 alumnos)", cex.names = 0.8, axes = FALSE)
  axis(1); text(cm$mse_prueba + 0.05, b, sprintf("%.2f", cm$mse_prueba), adj = 0, cex = 0.75, col = TX)
})

# Cifras auxiliares para el texto
li <- lm(G3 ~ failures * higher, datos); a <- anova(lm(G3 ~ failures + higher, datos), li)
sq <- summary(lm(G3 ~ poly(absences, 2), datos))$coefficients
cat(sprintf("n=%d media=%.2f sd=%.2f mediana=%.1f min=%d max=%d\n", nrow(datos), mean(datos$G3), sd(datos$G3), median(datos$G3), min(datos$G3), max(datos$G3)))
cat(sprintf("anova interaccion F=%.2f p=%.2g\n", a$F[2], a$`Pr(>F)`[2])); print(coef(li))
cat(sprintf("p cuadratico absences=%.3g\n", sq[3, 4]))
cat(sprintf("lambda ridge=%.4f lasso min=%.4f 1se=%.4f\n", cvr$lambda.min, cvl$lambda.min, cvl$lambda.1se))
lf <- summary(lm(G3 ~ ., datos)); cat(sprintf("R2 full=%.3f adj=%.3f\n", lf$r.squared, lf$adj.r.squared))
cat("G3=0 con G2=0:", sum(por$G3 == 0 & por$G2 == 0), "de", sum(por$G3 == 0), "\n")
cat("escuelas:"); print(table(datos$school)); cat("train", length(train), "test", nrow(x) - length(train), "\n")

# 9. Modelos lineales generalizados: faltas observadas vs Poisson, y probabilidades de la logística
lp <- R("logistica_prob_prueba.csv")
fig("glm", 7, 3.2, {
  par(mfrow = c(1, 2))
  a <- pmin(datos$absences, 15); obs <- table(factor(a, levels = 0:15)); esp <- dpois(0:14, mean(datos$absences)) * nrow(datos)
  esp <- c(esp, nrow(datos) - sum(esp))
  plot(NULL, xlim = c(-0.5, 15.5), ylim = c(0, max(obs) * 1.08), xlab = "Faltas (15 = 15 o más)", ylab = "Alumnos", main = "")
  grilla(pretty(c(0, max(obs))))
  rect(0:15 - 0.4, 0, 0:15 + 0.4, as.numeric(obs), col = AZ, border = NA)
  points(0:15, esp, pch = 19, col = NA_, cex = 0.9); lines(0:15, esp, col = NA_, lwd = 1.2)
  legend("topright", c("Observado", "Esperado con Poisson"), pch = c(15, 19), col = c(AZ, NA_), bty = "n", cex = 0.8)
  boxplot(prob_aprobar ~ factor(real, levels = c("No", "Si")), data = lp, col = c("#fbd9c9", "#cfe2f8"), border = c(NA_, AZ), lwd = 0.9,
          names = c("Reprobó", "Aprobó"), xlab = "Resultado real (prueba)", ylab = "Prob. estimada de aprobar", frame = FALSE, outcol = GR, ylim = c(0, 1))
  abline(h = c(0.5, 0.8), lty = 2, col = GR); text(2.45, c(0.5, 0.8) + 0.04, c("0.5", "0.8"), col = TX, cex = 0.7, adj = 1)
})
