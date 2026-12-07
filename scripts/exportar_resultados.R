suppressMessages({library(glmnet); library(leaps); library(boot)})
por <- read.csv("data/student-por.csv", sep=";", stringsAsFactors=TRUE)
datos <- subset(por, G3>0); datos$G1<-NULL; datos$G2<-NULL
num <- sapply(datos, is.numeric)
w <- function(df, f) write.csv(df, file.path("resultados", f), row.names=FALSE)
# correlaciones
cg <- cor(datos[,num])[,"G3"]; cg <- cg[names(cg)!="G3"]
w(data.frame(variable=names(cg), r=round(cg,3)), "correlaciones_g3.csv")
# PCA
X <- datos[,num]; X$G3<-NULL; pca <- prcomp(X, scale=TRUE)
ve <- pca$sdev^2/sum(pca$sdev^2)
w(data.frame(componente=paste0("PC",1:13), eigenvalor=round(pca$sdev^2,3), prop_varianza=round(ve,4), acumulada=round(cumsum(ve),4), cor_G3=round(as.numeric(cor(datos$G3,pca$x)),3)), "pca_varianza.csv")
w(data.frame(variable=rownames(pca$rotation), round(pca$rotation[,1:4],3)), "pca_cargas.csv")
# lm full
lmf <- lm(G3~., datos); s <- summary(lmf)$coefficients
w(data.frame(termino=rownames(s), estimado=round(s[,1],3), error_std=round(s[,2],3), t=round(s[,3],2), p=signif(s[,4],3)), "regresion_completa.csv")
# interaccion
li <- lm(G3~failures*higher, datos); nd <- expand.grid(failures=0:3, higher=c("no","yes"))
nd$pred <- round(predict(li, nd),3)
obs <- aggregate(G3~failures+higher, datos, function(z) c(media=mean(z), n=length(z)))
obs <- data.frame(failures=obs$failures, higher=obs$higher, media_obs=round(obs$G3[,1],3), n=obs$G3[,2])
w(merge(nd, obs, all.x=TRUE), "interaccion.csv")
# absences CV
set.seed(17); L<-K<-numeric(6)
for(i in 1:6){g<-glm(G3~poly(absences,i),data=datos); L[i]<-cv.glm(datos,g)$delta[1]; K[i]<-cv.glm(datos,g,K=10)$delta[1]}
lg <- cv.glm(datos, glm(G3~log(absences+1),data=datos))$delta[1]
w(data.frame(grado=1:6, LOO=round(L,4), kfold10=round(K,4), log_LOO=round(lg,4)), "cv_absences.csv")
# curvas ajustadas de G3 ~ poly(absences, grado) y log(absences+1), para el recorrido
gr <- data.frame(absences=0:32); aj <- gr
for(i in 1:6) aj[[paste0("grado",i)]] <- round(predict(lm(G3~poly(absences,i),datos), gr),3)
aj$log <- round(predict(lm(G3~log(absences+1),datos), gr),3)
w(aj, "absences_ajustes.csv")
# subset selection
p <- 39; rf <- regsubsets(G3~., datos, nvmax=p, method="forward"); fs <- summary(rf)
set.seed(1); folds <- sample(rep(1:10, length=nrow(datos))); ce <- matrix(NA,10,p)
for(j in 1:10){bf<-regsubsets(G3~., datos[folds!=j,], nvmax=p, method="forward"); tm<-model.matrix(G3~., datos[folds==j,])
 for(i in 1:p){ci<-coef(bf,id=i); ce[j,i]<-mean((datos$G3[folds==j]-tm[,names(ci)]%*%ci)^2)}}
w(data.frame(n_variables=1:p, cv_mse=round(colMeans(ce),4), bic=round(fs$bic,2), cp=round(fs$cp,2), r2_ajustado=round(fs$adjr2,4)), "seleccion_variables.csv")
n.best <- which.min(colMeans(ce)); n.bic <- which.min(fs$bic)
# orden en que entra cada variable en la seleccion delantera (datos completos)
wh <- fs$which[,-1]; ent <- sapply(1:p, function(k) setdiff(colnames(wh)[wh[k,]], if(k>1) colnames(wh)[wh[k-1,]] else character(0))[1])
w(data.frame(paso=1:p, variable=ent), "seleccion_orden.csv")
# glmnet
x <- model.matrix(G3~., datos)[,-1]; y <- datos$G3
set.seed(1); train <- sample(1:nrow(x), nrow(x)/2); test <- -train; yt <- y[test]
grid <- 10^seq(10,-2,length=100)
set.seed(1); cvr <- cv.glmnet(x[train,], y[train], alpha=0); rm <- glmnet(x[train,], y[train], alpha=0, lambda=grid)
mse <- function(pr) mean((pr-yt)^2)
m.ridge <- mse(predict(rm, s=cvr$lambda.min, newx=x[test,]))
set.seed(1); cvl <- cv.glmnet(x[train,], y[train], alpha=1); lm2 <- glmnet(x[train,], y[train], alpha=1, lambda=grid)
# trayectoria de Lasso en entrenamiento: error de CV y coeficientes por lambda, para el recorrido
B <- as.matrix(cvl$glmnet.fit$beta)
tr <- data.frame(lambda=signif(cvl$lambda,4), cv_mse=round(cvl$cvm,4), cv_se=round(cvl$cvsd,4), n_vars=colSums(B!=0), round(t(B),4), check.names=FALSE)
w(tr, "lasso_trayectoria.csv")
w(data.frame(lambda_min=cvl$lambda.min, lambda_1se=cvl$lambda.1se), "lasso_lambdas.csv")
m.lasso <- mse(predict(lm2, s=cvl$lambda.min, newx=x[test,])); m.l1se <- mse(predict(cvl, s="lambda.1se", newx=x[test,]))
pesos <- 1/abs(as.numeric(coef(cvr, s=cvr$lambda.min))[-1])
set.seed(1); cva <- cv.glmnet(x[train,], y[train], alpha=1, penalty.factor=pesos, nfolds=10)
m.al <- mse(predict(cva, s=cva$lambda.min, newx=x[test,]))
dtr <- datos[train,]; dte <- datos[test,]
m.nulo <- mse(mean(y[train])); m.full <- mse(predict(lm(G3~., dtr), dte)); m.int <- mse(predict(lm(G3~failures*higher, dtr), dte))
ft <- regsubsets(G3~., dtr, nvmax=p, method="forward"); c1<-coef(ft,n.best); c2<-coef(ft,n.bic)
mm <- model.matrix(G3~., dte); m.fwd <- mse(mm[,names(c1)]%*%c1); m.bic <- mse(mm[,names(c2)]%*%c2)
nv <- function(cf) sum(cf[-1]!=0)
res <- data.frame(
 modelo=c("Nulo (media)","Interacción failures×higher","Regresión múltiple completa",paste0("Sel. delantera CV (",n.best," vars)"),paste0("Sel. delantera BIC (",n.bic," vars)"),"Ridge","Lasso (λ min)","Lasso (λ 1se)","Lasso adaptativo"),
 familia=c("Referencia","Mínimos cuadrados","Mínimos cuadrados","Selección","Selección","Regularización","Regularización","Regularización","Regularización"),
 n_variables=c(0,3,39,n.best,n.bic,39,nv(coef(cvl,s="lambda.min")[,1]),nv(coef(cvl,s="lambda.1se")[,1]),nv(coef(cva,s="lambda.min")[,1])),
 mse_prueba=c(m.nulo,m.int,m.full,m.fwd,m.bic,m.ridge,m.lasso,m.l1se,m.al))
res$rmse <- sqrt(res$mse_prueba); res$r2_prueba <- 1-res$mse_prueba/m.nulo
res[,4:6] <- round(res[,4:6],4)
w(res[order(res$mse_prueba),], "comparacion_modelos.csv")
# coeficientes: full data
la <- glmnet(x,y,alpha=1,lambda=grid)
l1 <- predict(la, type="coefficients", s=cvl$lambda.1se)[,1]; lmn <- predict(la, type="coefficients", s=cvl$lambda.min)[,1]
cb <- coef(rf, n.bic)
cf <- data.frame(variable=names(l1), lasso_min=round(lmn,3), lasso_1se=round(l1,3), en_bic=names(l1)%in%names(cb), bic_coef=round(ifelse(names(l1)%in%names(cb), cb[names(l1)], NA),3))
w(cf[cf$variable!="(Intercept)",], "coeficientes.csv")
# lasso path (full data, standardized display not needed)
cat("n=",nrow(datos)," removed=",sum(por$G3==0)," lambda.min=",cvl$lambda.min," 1se=",cvl$lambda.1se," R2 full=",summary(lmf)$r.squared,"\n")
print(res)

# ---- Modelos lineales generalizados: regresión logística (aprobar) y de Poisson (faltas) ----
dl <- datos; dl$aprobado <- factor(ifelse(dl$G3 >= 10, "Si", "No"), levels=c("No","Si")); dl$G3 <- NULL
ap.test <- dl$aprobado[test]
lf <- glm(aprobado ~ ., data=dl, family=binomial, subset=train)
pf <- ifelse(predict(lf, dl[test,], type="response") > .5, "Si", "No")
lr <- glm(aprobado ~ failures+higher+schoolsup+school+studytime+Medu+Dalc+absences+age+health, data=dl, family=binomial, subset=train)
pr <- predict(lr, dl[test,], type="response")
sl <- summary(lr)$coef
w(data.frame(termino=rownames(sl), estimado=round(sl[,1],3), error_std=round(sl[,2],3), z=round(sl[,3],2), p=signif(sl[,4],3), razon_momios=round(exp(sl[,1]),3)), "logistica_coef.csv")
um <- c(.5,.7,.8,.9)
lu <- do.call(rbind, lapply(um, function(u){ pd <- ifelse(pr>u,"Si","No")
  data.frame(umbral=u, exactitud=round(mean(pd==ap.test),3), alumnos_marcados=sum(pd=="No"),
             reprobados_detectados=sum(pd=="No" & ap.test=="No"), reprobados_total=sum(ap.test=="No"),
             proporcion_detectada=round(sum(pd=="No" & ap.test=="No")/sum(ap.test=="No"),3)) }))
w(lu, "logistica_umbrales.csv")
w(data.frame(prob_aprobar=round(pr,4), real=as.character(ap.test)), "logistica_prob_prueba.csv")
dpo <- datos; dpo$G3 <- NULL
mpo <- glm(absences ~ ., data=dpo, family=poisson, subset=train)
mqp <- glm(absences ~ ., data=dpo, family=quasipoisson, subset=train)
mli <- lm(absences ~ ., data=dpo, subset=train)
sp <- summary(mpo)$coef; sq <- summary(mqp)$coef
w(data.frame(termino=rownames(sp), estimado=round(sp[,1],3), cambio_multiplicativo=round(exp(sp[,1]),3), p_poisson=signif(sp[,4],3), p_quasipoisson=signif(sq[,4],3)), "poisson_coef.csv")
at <- dpo$absences[test]
disp <- sum(resid(mpo, type="pearson")^2)/mpo$df.residual
w(data.frame(
  concepto=c("exactitud_trivial_Si","exactitud_logistica_completa","exactitud_logistica_reducida","media_faltas","varianza_faltas","dispersion_poisson",
             "signif_poisson","signif_quasipoisson","mse_nulo","mse_lineal","mse_poisson"),
  valor=round(c(mean(ap.test=="Si"), mean(pf==ap.test), mean(ifelse(pr>.5,"Si","No")==ap.test), mean(datos$absences), var(datos$absences), disp,
    sum(sp[-1,4]<.05), sum(sq[-1,4]<.05), mean((at-mean(dpo$absences[train]))^2), mean((at-predict(mli,dpo[test,]))^2),
    mean((at-predict(mpo,dpo[test,],type="response"))^2)),4)), "glm_resumen.csv")
