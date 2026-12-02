#' ---
#' title: "Zadanie 8: Regresny model energetickej zataze na chladenie"
#' author: "Jozef Barčák"
#' output: html_document
#' ---
#'
#' Cielom je prelozit vhodny regresny model pre data Energy Efficiency,
#' analyzovat jeho spravnost, vlastnosti rezidui a najst odlahle, pakove
#' a vplyvne body. Testy robime na hladine vyznamnosti $\alpha = 0.05$.
#'
#' Vyber dat: moje ID 128090 modulo 4 je 2, preto modelujem $Y_2$
#' (Cooling Load, zataz na chladenie v kWh/m²) pre prvu polovicu dat,
#' teda riadky 1 az 384.

#+ message = FALSE
library(readxl)
library(corrplot)
library(car)
library(mctest)
library(leaps)
library(performance)
library(see)
library(ggfortify)
library(randtests)
library(MASS)
library(lmtest)
library(sandwich)
library(olsrr)

#'
#'# 1. Data
data <- read_xlsx("ENB2012_data.xlsx")
dim(data)
128090 %% 4
#' Zo vsetkych 768 riadkov berieme prvu polovicu (riadky 1 az 384). Stlpec
#' 9 je $Y_1$ (vykurovanie), ten nepotrebujeme, nechavame $X_1$ az $X_8$
#' a $Y_2$.
d <- data[1:384, c(1:8, 10)]
str(d)
summary(d)
sum(is.na(d))
#' Mame 384 budov a 9 premennych, chybajuce hodnoty nie su. $Y_2$ je od
#' 10.90 do 45.97 kWh/m², priemer 23.08. Vysku $X_5$ maju budovy len 3.5
#' alebo 7 m. Orientacia $X_6$ ma hodnoty 2 az 5. V prvej polovici dat je
#' plocha zasklenia $X_7$ len 0, 0.1 alebo 0.25 (hodnota 0.4 je az v druhej
#' polovici).
#'
#' Premenne $X_1$ az $X_5$ opisuju tvar budovy. Tvarov je len 12:
unique(d[, 1:5])
#' Kazdy tvar je v datach s 4 orientaciami a roznym zasklenim.

pairs(d, pch = 16, cex = 0.5, col = "darkblue",
      main = "Bodove grafy vsetkych premennych")
corrplot.mixed(cor(d))
#' Najsilnejsie s $Y_2$ suvisi vyska $X_5$ (0.89) a plocha strechy $X_4$
#' (-0.85). Dalej $X_2$ (-0.65), $X_1$ (0.61) a $X_3$ (0.44). Zasklenie $X_7$
#' ma korelaciu len 0.17, orientacia $X_6$ (0.01) a distribucia zasklenia
#' $X_8$ (0.04) skoro ziadnu.
#'
#' Medzi premennymi tvaru su velmi silne korelacie: $X_1$ a $X_2$ (-0.99),
#' $X_4$ a $X_5$ (-0.97). To je signal multikolinearity. $X_6$, $X_7$ a $X_8$
#' spolu ani s tvarom nekoreluju (0.00), lebo su v datach nastavene
#' rovnomerne pre kazdy tvar.

#'
#'# 2. Model so vsetkymi premennymi
m1 <- lm(Y2 ~ ., data = d)
summary(m1)
#' Pri $X_4$ je NA, model ho nevie odhadnut. Plocha povrchu je sucet plochy
#' stien a dvoch striech (podlaha a strecha), teda $X_2 = X_3 + 2X_4$:
summary(d$X2 - d$X3 - 2 * d$X4)
#' Rozdiel je vzdy 0, $X_4$ je presne linearna kombinacia $X_2$ a $X_3$,
#' preto ho vynechame.
m2 <- lm(Y2 ~ X1 + X2 + X3 + X5 + X6 + X7 + X8, data = d)
summary(m2)
#' F test modelu ako celku ma p-hodnotu < 2.2e-16, zamietame $H_0$, model
#' ma vyznam. Adjusted R-squared je 0.8773, model vysvetluje asi 88 %
#' variability $Y_2$. Orientacia $X_6$ ma p-hodnotu 0.496, nie je vyznamna.

#'
#'# 3. Multikolinearita
vif(m2)
#' VIF je pre $X_1$ 105.5, pre $X_2$ 201.5 a pre $X_5$ 31.2, vsetko nad
#' kritickou hodnotou 10. Multikolinearita je silna.

#'
#'# 4. Vyber premennych
step(m2)
#' Funkcia step podla AIC vynecha len $X_6$ a necha
#' $X_1, X_2, X_3, X_5, X_7, X_8$.
m3 <- lm(Y2 ~ X1 + X2 + X3 + X5 + X7 + X8, data = d)
vif(m3)
mctest(m3, type = "b")
#' Multikolinearita v modeli m3 zostala, VIF su rovnake (105.5, 201.5,
#' 7.5, 31.2). mctest ju odhalil 4 zo 6 celkovych diagnostik (napr.
#' Condition Number 561.6) a pri $X_1$, $X_2$ a $X_5$ aj podla Kleina.
#' Odhady koeficientov su preto nestabilne.
#'
#' Najlepsie podmnoziny premennych hladame balikom leaps.
subset_fit <- regsubsets(Y2 ~ X1 + X2 + X3 + X5 + X6 + X7 + X8, data = d,
                         nbest = 1)
s <- summary(subset_fit)
s$outmat
s$bic
plot(subset_fit, main = "Najlepsie podmnoziny premennych podla BIC")
#' Najnizsie BIC (-773.7) ma model s tromi premennymi $X_1, X_5, X_7$.
#' Ako stvrta sa prida $X_8$ (BIC -771.6). V tychto modeloch nie su $X_2$
#' a $X_3$, takze multikolinearitu odstranime. Porovname model s $X_8$
#' a bez neho.
m4 <- lm(Y2 ~ X1 + X5 + X7, data = d)
m5 <- lm(Y2 ~ X1 + X5 + X7 + X8, data = d)
AIC(m3, m4, m5)
BIC(m3, m4, m5)
anova(m4, m5)
#' $H_0$: modely su rovnocenne, $H_1$: zlozitejsi model je lepsi.
#' p-hodnota 0.0495 < 0.05, zamietame $H_0$, $X_8$ v modeli nechame.
#' AIC je tiez nizsie pre m5 (1989.7) ako pre m4 (1991.6). BIC je nizsie
#' pre m4 (2011.3 oproti 2013.4), lebo za kazdu premennu penalizuje viac.
#' Rozhodujeme podla anova testu na hladine 0.05.
anova(m5, m3)
#' Model m3 je podla anova testu lepsi ako m5 (p-hodnota 0.005) a ma aj
#' nizsie AIC (1982.9). Rozdiel v Adjusted R-squared je vsak maly
#' (0.8775 a 0.8746) a m3 ma VIF az 201.5. Vyberame preto model m5 bez
#' multikolinearity.
summary(m5)
vif(m5)
#' Vybrany model je
#'
#' $$\hat{Y_2} = 13.20 - 34.13 X_1 + 6.31 X_5 + 19.06 X_7 + 0.21 X_8$$
#'
#' - F test: p-hodnota < 2.2e-16, model ma vyznam.
#' - Vsetky koeficienty su vyznamne, $X_1$, $X_5$ a $X_7$ s p-hodnotou
#'   < 2e-16, $X_8$ tesne (0.0495).
#' - Adjusted R-squared je 0.8746, model vysvetluje 87 % variability $Y_2$.
#'   Residual standard error je 3.199.
#' - VIF su 3.18 a 1.00, multikolinearita nie je.
#'
#' Vyssia budova (7 m oproti 3.5 m) ma zataz na chladenie o
#' $3.5 \cdot 6.31 = 22.1$ kWh/m² vacsiu. Zasklenie 0.25 oproti 0 zvysi
#' zataz o $0.25 \cdot 19.06 = 4.8$ kWh/m². Pri rovnakej vyske ma
#' kompaktnejsia budova (vacsie $X_1$) mensiu zataz.

#'
#'# 5. Analyza rezidui
par(mfrow = c(2, 3))
plot(m5, which = 1:6)
par(mfrow = c(1, 1))
#' - Residuals vs Fitted: body su v dvoch skupinach (nizke a vysoke budovy).
#'   Pri vysokych budovach (fitted nad 25) je rozptyl rezidui vacsi.
#' - Q-Q graf: na koncoch sa body odklanaju od priamky, najma vpravo hore.
#' - Scale-Location: cervena krivka rastie, rozptyl rastie s fitted hodnotou.
#' - Cook's distance: najvacsie hodnoty maju body 20, 308 a 356, ale vsetky
#'   su pod 0.04.
#'
#' Prehladnejsie grafy:
#+ fig.width = 10, fig.height = 10
check_model(m5)
#' check_model ukazuje to iste: krivka v Homogeneity of Variance rastie,
#' body v Normality of Residuals sa vpravo odklanaju od ciary. VIF su pod 5
#' a vsetky body su vo vnutri hranic Cookovej vzdialenosti.
#+ fig.width = 7, fig.height = 5
autoplot(m5)
#' Typy rezidui: bezne $y_i - \hat{y_i}$, standardizovane a studentizovane.
rr <- residuals(m5)
rs <- rstandard(m5)
rss <- rstudent(m5)
x <- seq_along(rr)
matplot(x, cbind(rr, rs, rss), type = "b", pch = 16, cex = 0.5,
        col = c("black", "blue", "red"),
        main = "Bezne, standardizovane a studentizovane rezidua",
        xlab = "poradie", ylab = "rezidua")
#' Bezne rezidua su od -8.2 do 10.8. Standardizovane a studentizovane su
#' skoro rovnake a vacsinou medzi -2 a 2.
#'
#' Nahodnost a nekorelovanost rezidui
turning.point.test(rr)
#' $H_0$: rezidua su nahodne. p-hodnota 0.182 > 0.05, nezamietame $H_0$.
dwtest(m5)
#' $H_0$: rezidua nie su autokorelovane. DW = 1.12, p-hodnota < 2.2e-16,
#' zamietame $H_0$, susedne rezidua su kladne korelovane. Je to sposobene
#' poradim riadkov. Za sebou su vzdy styri riadky tej istej budovy, ktore
#' sa lisia len orientaciou $X_6$. Model ich predikuje rovnako, preto maju
#' podobne rezidua.
#'
#' Normalita rezidui
shapiro.test(rr)
qqnorm(rr, main = "Q-Q graf rezidui", xlab = "teoreticke kvantily",
       ylab = "rezidua")
qqline(rr, col = "red")
#' $H_0$: rezidua su normalne rozdelene. p-hodnota 1.66e-11 < 0.05,
#' zamietame $H_0$, rezidua nie su normalne. Q-Q graf ukazuje tazsie chvosty,
#' hlavne vpravo. Pri rozsahu 384 je test citlivy, ale odklon je vidno aj
#' na grafe. Pozor teda na t testy a F test.
#'
#' Homoskedasticita, Goldfeld-Quandt test s usporiadanim podla fitted
gqtest(m5, order.by = fitted(m5), data = d)
#' $H_0$: rozptyl rezidui je konstantny. GQ = 5.48, p-hodnota < 2.2e-16,
#' zamietame $H_0$, rozptyl rezidui rastie s fitted hodnotou
#' (heteroskedasticita). To potvrdzuje aj Scale-Location graf.
#'
#' Rezidua nie su normalne a nemaju konstantny rozptyl. Preto porovname
#' koeficienty s robustnou regresiou a testy s robustnymi smerodajnymi
#' chybami.
m5_rob <- rlm(formula(m5), data = d)
cbind(OLS = coef(m5), Robust = coef(m5_rob))
coeftest(m5_rob)
coeftest(m5, vcov = vcovHC(m5))
#' Robustne koeficienty su blizko OLS (napr. $X_1$ -31.64 oproti -34.13,
#' $X_5$ 6.17 oproti 6.31). Aj s robustnymi chybami su $X_1$, $X_5$ a $X_7$
#' vyznamne (p < 2e-16). $X_8$ ma p-hodnotu 0.020 v robustnej regresii
#' a 0.049 s robustnymi chybami, v oboch pripadoch pod 0.05.
#' Zavery o vyznamnosti sa nemenia.

#'
#'# 6. Odlahle, pakove a vplyvne body
influencePlot(m5)
#' influencePlot oznacil body 20, 68, 308, 356 (studentizovane rezidua 2.89
#' az 3.45) a body 1, 2 (najvacsia pakova hodnota hat 0.029). Zvisla
#' ciara je hranica pre pakove body $2 \cdot 5/384 = 0.026$ (5 parametrov
#' modelu). Nad nou su len body 1 az 4, prva budova ($X_1 = 0.98$) bez
#' zasklenia, ale maju male studentizovane reziduum (-0.82). Cookova vzdialenost je
#' najviac 0.034, daleko pod 1, ziadny bod nie je silno vplyvny.
outlierTest(m5)
#' Najvacsie studentizovane reziduum ma bod 68 (3.45), ale Bonferroniho
#' p-hodnota je 0.239 > 0.05, takze test ziadny bod neoznacil za odlahly.
ols_plot_cooksd_bar(m5)
ols_plot_resid_stand(m5)
#' olsrr pouziva hranicu Cookovej vzdialenosti $4/n = 0.0104$ a nad nou je
#' viacero bodov. Najvacsie hodnoty (okolo 0.03) maju 308, 20, 259 a 356.
#'
#' Ako vyzeraju body s najvacsimi reziduami:
d[c(20, 68, 308, 356), ]
fitted(m5)[c(20, 68, 308, 356)]
#' Vsetky styri su ta ista budova ($X_1 = 0.79$, vyska 7 m) s orientaciou
#' $X_6 = 5$ (zapad), len s inym zasklenim. Skutocna zataz (39.44 az 45.97)
#' je asi o 9 az 10 kWh/m² vacsia ako predikcia (30.39 az 35.57).
d[17:20, ]
#' Ta ista budova bez zasklenia ma pri orientacii 2 zataz 37.73, pri
#' orientacii 3 a 4 len 31.27 a 30.93 a pri orientacii 5 az 39.44. Pri
#' tejto budove teda orientacia meni zataz, v modeli vsak orientacia nie je.
#' Nie su to chyby merania.
#'
#' Porovname koeficienty bez tychto styroch bodov.
m6 <- update(m5, subset = -c(20, 68, 308, 356))
cbind(povodny = coef(m5), bez_4_bodov = coef(m6))
summary(m6)
#' Bez styroch bodov sa koeficienty zmenia len malo (napr. $X_1$ z -34.13
#' na -32.20, $X_5$ z 6.31 na 6.15). Adjusted R-squared stupne z 0.8746 na
#' 0.8819 a Residual standard error klesne z 3.199 na 3.033. $X_8$ ma teraz
#' p-hodnotu 0.009.

#'
#'# 7. Analyza modelu bez styroch bodov
par(mfrow = c(2, 3))
plot(m6, which = 1:6)
par(mfrow = c(1, 1))
rr6 <- residuals(m6)
turning.point.test(rr6)
dwtest(m6)
shapiro.test(rr6)
gqtest(m6, order.by = fitted(m6), data = d[-c(20, 68, 308, 356), ])
influencePlot(m6)
outlierTest(m6)
#' - Turning point test: p-hodnota 0.061 > 0.05, rezidua su nahodne.
#' - Durbin-Watson: DW = 1.05, p < 2.2e-16, autokorelacia ostala.
#' - Shapiro-Wilk: p-hodnota 3.66e-10, rezidua stale nie su normalne.
#' - Goldfeld-Quandt: GQ = 4.91, p < 2.2e-16, heteroskedasticita ostala.
#' - influencePlot teraz oznacil nove body 116, 161, 259, 305
#'   (studentizovane rezidua 2.99 az 3.53) a outlierTest opat ziadny bod
#'   neoznacil (Bonferroni p = 0.180).
#'
d[c(116, 161, 259, 305), ]
#' Po vynechani styroch bodov sa vlastnosti rezidui nezlepsili. Nove body
#' s rezidualmi nad 3 su opat ta ista budova ($X_1 = 0.79$, vyska 7 m),
#' len s inou orientaciou a zasklenim. Vynechavanim by sme postupne
#' odstranovali vsetky merania tejto budovy.
#'
#' Rozhodnutie: body nevynechame. Nie su to chyby, outlierTest ich
#' neoznacil za odlahle, Cookova vzdialenost je mala (najviac 0.034)
#' a koeficienty sa bez nich menia len malo. Ako vysledny model nechavame
#' m5 na vsetkych 384 datach.

#'
#'# 8. Zaver
#'
#' - Modelujem $Y_2$ (zataz na chladenie) pre prvu polovicu dat (384 budov),
#'   lebo 128090 mod 4 = 2.
#' - $X_4$ sa neda odhadnut, lebo $X_2 = X_3 + 2X_4$. Model zo step funkcie
#'   ma VIF az 201.5, silna multikolinearita.
#' - Vybrany model podla BIC (leaps) a anova testu:
#'   $\hat{Y_2} = 13.20 - 34.13 X_1 + 6.31 X_5 + 19.06 X_7 + 0.21 X_8$,
#'   Adjusted R-squared 0.8746, VIF najviac 3.18.
#' - Najviac zataz na chladenie zvysuje vyska budovy a zasklenie.
#' - Rezidua su nahodne (turning point p = 0.182), ale nie su normalne
#'   (p = 1.66e-11), su autokorelovane kvoli poradiu dat (DW = 1.12) a ich
#'   rozptyl rastie s fitted hodnotou (GQ p < 2.2e-16).
#' - Robustna regresia a robustne smerodajne chyby daju podobne koeficienty
#'   a rovnake zavery o vyznamnosti.
#' - Odlahle body 20, 68, 308, 356 su ta ista budova so zapadnou orientaciou.
#'   outlierTest ich neoznacil (Bonferroni p = 0.239), Cookova vzdialenost
#'   je najviac 0.034. Bez nich sa model zlepsi len malo a objavia sa nove
#'   podobne body, preto ich nevynechavame.
