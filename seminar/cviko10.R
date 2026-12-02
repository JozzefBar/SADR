#' ---
#' title: "Regresna analyza2"
#' author: "Jozef Barčák"
#' ---
#'
library(latexpdf)
library(ggplot2)
library(datarium)
library(corrplot)
library(car)
library(mctest)
library(leaps)
library(see)
library(performance)
library(ggfortify)
library(randtests)
library(MASS)
library(lmtest)
library(sandwich)
library(olsrr)
#' Zopakujeme priklad s datami marketing, znazornenie, vypocty
#'
head(marketing)
str(marketing)
pairs(marketing,pch=16,col="darkblue")
#' Korelacie, znazornene
corrplot.mixed(cor(marketing))
#' Multikolinearita (pomocou korelac. koef) sa nepreukazala.
#' Skoro ziadna linearna zavislost medzi sales a new. Linearny model
mlr1 <- lm(sales~.,data=marketing)
summary(mlr1)
mlr2 <- lm(sales~youtube+facebook,data=marketing)
summary(mlr2)
#' Vhodnost modelov, informacne kriteria
AIC(mlr1,mlr2)
#' anova test
anova(mlr1,mlr2)
#' Nezamietame H0, niet rozdielov medzi modelmi, vyberame jednoduchsi
#'
#'# Kolinearita a jej odhalenie
#'
#' VIF
vif(mlr1)
#' nizke hodnoty (kriticke >10) teda nie multikolinearita
#' Suhrna diagnostika, mctest
mctest(mlr1,type="b")
#' Multikolinearita iba Farrar, ten koeficient je citlivy na velkost
#' vzorky, pri velkych rozsahoch detekuje multikolinearitu
#' Nie multikolinearita, skor premenna newspaper nema informacnu
#' hodnotu pre zavislu premennu.
omcdiag(mlr1)
imcdiag(mlr1)
#' este vlastne cisla mat
eigprop(mlr1)
#' medzna hodnota vid graf
mc.plot(mlr1)
#'# Riesenie multikolinearity, overfittingu
#'
lm_fit <- step(mlr1)
#' Uz v druhom kroku najnizsie AIC, zavisla sa modeluje
#' iba facebook a youtube premennou
#' Teraz kniznica leaps
subset_fit <- regsubsets(sales~.,marketing,nbest=3)
subset_fit
summary(subset_fit)
graphics.off()
plot(subset_fit)
#' vizualne sme overili, ze najlepsi je i+y+f
s <- summary(subset_fit)
best_id <- which.min(s$bic)
best_id
coef(subset_fit,id=best_id)
#'# Analyza rezidui
#'
#' Najprv bezne rezidua $y_i-\hat{y_i}=\epsilon_i$
graphics.off()
par(mfrow=c(2,2))
plot(mlr2)
graphics.off()
par(mfrow=c(2,3))
plot(mlr2,which=1:6)
#' krajsie grafy
dev.new()
check_model(mlr2)
check_collinearity(mlr2)
autoplot(mlr2)
#' Vypocitame jednotlive typy rezidui a znazornime
rr <- residuals(mlr2)
rs <- rstandard(mlr2)
rss <- rstudent(mlr2)
par(mfrow=c(1,1))
x <- seq_along(rr)
matplot(x,cbind(rr,rs,rss),type="b",pch=16,cex=0.5,
        col=c("black","blue","red"))
#'# testy pre rezidua
#' Nahodnost, nekorelovanost
turning.point.test(mlr2$residuals)#su nahodne
dwtest(mlr2)# nekorelovane
#' normalita rezidui
shapiro.test(rr)
#' Nie su normalne rozdelene, pozor na  t testy a ANOVA/F testy
#' ale rozsah vyberu je 200, citlivost testu
qqnorm(rr)
qqline(rr,col="red")
#' Aj ked rezidua nie su normalne rozdelene, moznost
#' robustna regresia a porovnanie koeficientov
mlr2_rob <- rlm(formula(mlr2),data=mlr2$model)
#' pozrieme ci sa koeficienty velmi lisia
cbind(OLS=coef(mlr2),Robust=coef(mlr2_rob))
coeftest(mlr2_rob)#test pre robustnu regresiu
#' pre klasicku regresiu
coeftest(mlr2,vcov=vcovHC(mlr2))
#' p hodnoty su nizke, koeficienty su vyznamne
#' homoskedasticita
#'  GQ test, usporiadat
gqtest(mlr2,order.by = fitted(mlr2),data=marketing)
#' p hodnota vysoka H0 plati, homoskedasticita
#'
#'# Vplyvne body regresie
#'
#' Cook distance
influencePlot(mlr2)
#' Body, ktore mozu vplyvat na kvalitu regresie
#' su indexovane 131,6,176
#' Test najextremnejsich rezidui
outlierTest(mlr2)
marketing[c(131,6,176),]
#' porovnajme ako vyzeraju koeficienty modelov
#' bez vplyvnych hodnot a potom sa rozhodneme
#' o ich zotrvani v modeli
mlr2_no131 <- update(mlr2,subset=-131)
mlr2_no131_6 <- update(mlr2,subset=-c(131,6))
#' pozrieme koeficienty modelov
cbind(
  povodny = coef(mlr2),
  bez_131 = coef(mlr2_no131),
  bez_131_6 = coef(mlr2_no131_6)
)
#' vplyvne body inou kniznicou, dalsie grafy
ols_plot_cooksd_bar(mlr2)
ols_plot_resid_stand(mlr2)
