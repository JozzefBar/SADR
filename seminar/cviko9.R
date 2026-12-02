#' ---
#' title: "Regresna analyza, cast1"
#' author: "Jozef Barčák"
#' ---
library(latexpdf)
library(ggplot2)
#' priklad
#'
#' Data prednaska, prelozte regresnu priamku dvojicami
#'  (velkost, vypoctovy cas)
#'
x <- c(1,2,4,5,8)
y <- c(10,12,15,18,25)
plot(x,y,type="b",pch=16,xlab="velkost",ylab='cas')
#' Prelozenie priamky y=a+bx, zakladne charakteristiky,
#' ich vyznam.
lr1 <- lm(y~x)
lr1# malo ako vystup
summary(lr1)
summary.lm(lr1)
#' Charakteristiky vo vystupe
#'
#' Prva cast: residuals chyba ked nahradime
#' skutocnu hodnotu hodnotou odhadnutou z modelu.
#' Analyza rezidui je dolezita cast regresnej analyzy
#'
#' Druha cast: stlpec Estimate je odhad parametrov
#' a,b. Druhy a treti stlpec statistiky k testom, kde
#' nulovost koeficientov (dopisane, na fotke nebolo vidno)
#' $$H_0\quad \text{koeficient je nula} \qquad H_1 \quad \text{nie je nula}$$
#' V poslednom stlpci je vyhodnotenie testov
#' podla p-value, v nasom pripade pre koeficient a
#' p-hodnota<0.05, zamietame H0 koeficient nie je nula,
#' bazova funkcia je vyznamna, podobny vysledok
#' je pre druhy riadok pre b.
#' Toto vsetko plati za predpokladu, ze rezidua su
#' normalne rozdelene s nulovou strednou hodnotou
shapiro.test(lr1$residuals)
#'
#' Tretia cast
#' Residual standard error, prednaska, cim mensie cislo,
#' tym lepsie
#' Koeficient determinacie Multiple R-squared:  0.9894
#' cim blizsie 1, tym lepsie, 98% zavislosti y na x
#' vysvetluje nas model
#' Podobne citame aj Adjusted R-squared:  0.9858, to
#' korekcia vzhladom na pocet merani a pocet parametrov.
#' Posledny riadok F/ANOVA testom testujeme model
#' ako celok, ci ma vyznam. Nulova hypoteza je, ze staci
#' prelozit konstantu, nepotrebujeme modelovat, p-hodnota<0.05
#' Zamietame H0. Model plati.
#' Ine formy vystupu
library(report)
report(lr1)
library(equatiomatic)
extract_eq(lr1)
#' Dalsie charakteristiky
lr1$residuals#rezidua
lr1$coefficients#koeficienty
coef(lr1)
model.matrix(lr1)
anova(lr1)#F/ANOVA test
fitted(lr1)# odhady pre x
#' Odhady v novych bodoch
new_data <- data.frame(x=c(3,6,7))
predict(lr1,new_data)
#' Pasy spolahlivosti pre priamku, predikcne pasy
konf_int <- predict(lr1,interval = "confidence",
                    level=0.95)
konf_int
#' Pas predikcie
pred_int <- predict(lr1,interval = "prediction",
                    level=0.95)
pred_int
#' Vhodne je kreslit graf a intervaly
#' Vykreslime aj rezidua
barplot.default(lr1$residuals)
#' Hodnoty informacnych kriterii
AIC(lr1)
BIC(lr1)
#' Urobme este jeden model, ktory neuvazuje konstantu.
#' Konstanta (default) patri medzi bazove funkcie
lr2 <- lm(y~0+x)
summary(lr2)
AIC(lr1,lr2)
#' nizsia hodnota svedci v prospech modelu 1
BIC(lr1,lr2)
#' rovnaka interpretacia
#' Anova test pre dva modely, H0 modely su rovnocenne,
#' ak nezamietame, vyberame jednoduchsi model,
#' ak zamietame, jednoduchsi nestaci, musime uvazovat
#' zlozitejsie
anova(lr1,lr2)
#' Zamietame H0, vyberame zlozitejsi lr1
#' Ako zapisat prikaz pre zlozitejsie bazove funkcie
#' Pre tie iste data prelozme kvadraticku funkciu
lr3 <- lm(y~poly(x,2))
summary(lr3)
#' Radsej takyto tvar
lr4 <- lm(y~poly(x,2,raw=T))
summary(lr4)
anova(lr1,lr4)
#' nezamietame H0, modely su porovnatelne, vyberame
#' jednoduchsi model
#' este ina bazova funkcia
lr5 <- lm(y~x+I(cos(x)))
summary(lr5)
#' Priklad
#'
#' Analyzujeme ako sa meni priemerny cas odozvy servera y
#' v zavislosti od poctu subeznych pouzivatelov x,
#' prelozte vhodnu regresnu funkciu, charakteristiky
#' interpretujte
pouzivatelia <- c(10, 20, 30, 40, 50, 60, 70, 80, 90, 100, 110, 120)
odozva <- c(12, 15, 20, 28, 38, 55, 75, 100, 130, 165, 210, 260)
data_server <- data.frame(x = pouzivatelia, y = odozva)
plot(pouzivatelia,odozva,type="b",pch=16)
lr6 <- lm(odozva~pouzivatelia)
summary(lr6)
lr7 <- lm(odozva~pouzivatelia+I(pouzivatelia^2))
summary(lr7)
AIC(lr6,lr7)# v prospech lr7
anova(lr6,lr7)# v prospech lr7
#'# Transformacie nelinearnych vztahov
#' Data Mame data o pocte pouzivatelov aplikacie v
#' priebehu x tyzdnov. Rast je exponencialny,
#' co je typicke pre viralny efekt
tyzden <- 1:20
pouzivatel <- c(80.8,13.3, 36.4, 53.9,47.4, 27.9, 116.1,
               44.8, 161.4,  70.8,155.5, 224.6,  65.2, 150.5,
               194.2, 277.1, 285.4, 233.2, 325.0, 612.0)
rast <- data.frame(tyzden,pouzivatel)
plot(tyzden, pouzivatel, type="b",pch=16)
#' Logaritmicka transformacia
rast$log_pouzivatel <- log(rast$pouzivatel)
rast
ggplot(rast, aes(x = tyzden, y = log_pouzivatel)) +
  geom_point() +
  geom_smooth(method = "lm", se = TRUE, color = "blue") +
  ggtitle("Linearizácia log(Y) vs. x")
model <- lm(log_pouzivatel~tyzden,data=rast)
summary(model)
#' Hodnoty s korekciou a bez korekcie
s2 <- summary(model)$sigma^2
s2
log_a <- coef(model)[[1]]
b <- coef(model)[[2]]
log_a
b
rast$nekorigovany <- exp(log_a+b*rast$tyzden)
rast$korigovany <- exp(log_a+b*rast$tyzden+s2/2)
sqrt(mean((rast$pouzivatel-rast$nekorigovany)^2))
sqrt(mean((rast$pouzivatel-rast$korigovany)^2))
#'# Viacnasobna regresia
#'
#' Problem multikolinearity
#' Data marketing z balika datarium, zavisla premenna
#' je predaj, nezavisle premenne su tri, objem financii
#' vynalozeny na reklamu v troch mediach
library(datarium)
data("marketing")
head(marketing)
str(marketing)
#' modelujeme  sales pomocou premennych
pairs(marketing,pch=16)
#' Spocitame korelacne koeficienty, obrazok
library(corrplot)
corrplot.mixed(cor(marketing))
model1 <- lm(sales~.,data=marketing)
summary(model1)
model2 <- lm(sales~youtube+facebook,data=marketing)
summary(model2)
AIC(model1,model2)
anova(model1,model2)
#' Nie kazda nezavisla premenna vysvetluje zavislu,
#' vhodny prikaz step v zakladnom baliku, kriterium
#' vyberu najvhodnejsich premennych je AIC
step(model1)
