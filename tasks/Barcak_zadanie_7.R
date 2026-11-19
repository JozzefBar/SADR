#' ---
#' title: "Zadanie 7: Spektrum zavislosti a miery korelacie"
#' author: "Jozef Barčák"
#' output: html_document
#' ---
#'
#' Cielom je zistit, ako sa spravaju miery korelacie, ked vztah medzi X a Y
#' plynulo prechadza z linearneho na symetricku parabolu. Porovnavame pat
#' mier: Pearsonov koeficient, Spearmanov koeficient, Kendallovo $\tau$,
#' distance correlation (dCor) a MIC.
#'
#' Data generujeme s mojim osobnym cislom ID 128090, teda set.seed(128090).

#+ message = FALSE
library(ggplot2)
library(energy)
library(minerva)

#'
#'# 1. Generovanie dat
#'
#' X je 400 hodnot z rovnomerneho rozdelenia na intervale $[-3, 3]$ a sum
#' $\varepsilon$ je 400 hodnot z $N(0, 0.4^2)$. X aj sum vygenerujeme raz
#' a pre vsetky $\alpha$ pouzivame tie iste.
set.seed(128090)
X <- runif(400, -3, 3)
eps <- rnorm(400, 0, 0.4)
summary(X)
mean(X^2)
#' Pre $\alpha = 0, 0.1, \dots, 1$ pocitame
#'
#' $$Y = (1-\alpha)X + \alpha\left(X^2 - \overline{X^2}\right) + \varepsilon$$
#'
#' $\overline{X^2}$ je priemer hodnot $X^2$ (2.96, teoreticky 3). Pri
#' $\alpha = 0$ je vztah linearny ($Y = X + \varepsilon$), pri $\alpha = 1$
#' je to parabola $Y = X^2 - \overline{X^2} + \varepsilon$, ktora je
#' symetricka okolo 0.
#'
#' Pre kazde $\alpha$ vypocitame Y a vsetkych 5 mier. Body (X, Y) ukladame do
#' tabulky body pre graf 1, miery do tabulky miery, jeden riadok je jedno
#' $\alpha$.
alpha <- seq(0, 1, by = 0.1)
body <- data.frame()
miery <- data.frame(alpha = alpha, Pearson = 0, Spearman = 0, Kendall = 0,
                    dCor = 0, MIC = 0)
for (i in 1:length(alpha)) {
  Y <- (1 - alpha[i]) * X + alpha[i] * (X^2 - mean(X^2)) + eps
  body <- rbind(body, data.frame(alpha = alpha[i], X = X, Y = Y))
  miery[i, 2:6] <- c(cor(X, Y),
                     cor(X, Y, method = "spearman"),
                     cor(X, Y, method = "kendall"),
                     dcor(X, Y),
                     mine(X, Y)$MIC)
}

#'
#'# 2. Graf 1 - bodove grafy
ggplot(body, aes(x = X, y = Y)) +
  geom_point(size = 0.5, color = "steelblue") +
  facet_wrap(~ alpha) +
  labs(title = "Zavislost Y od X pre alpha = 0, 0.1, ..., 1",
       x = "X", y = "Y") +
  theme_minimal()
#' Pri $\alpha = 0$ lezia body okolo priamky, Y rastie s X. Pri
#' $\alpha = 0.1$ je vztah stale rastuci, len mierne zakriveny. Od
#' $\alpha = 0.2$ ma graf minimum a lava cast je plocha alebo mierne klesa.
#' S rastucim $\alpha$ sa minimum posuva k 0 a lava vetva je strmsia. Pri
#' $\alpha = 1$ je to symetricka parabola s minimom pri X = 0 a Y od
#' priblizne -3.5 do 6.
#'
#' Kde je minimum, zistime z derivacie:
#' $Y' = (1-\alpha) + 2\alpha X = 0$, teda $X = -\frac{1-\alpha}{2\alpha}$.
#' Toto X je v intervale $[-3, 3]$, ked $\alpha \geq 1/7 \approx 0.14$.
#' Pri $\alpha = 0$ a 0.1 je teda vztah rastuci (monotonny), od
#' $\alpha = 0.2$ uz nie. Minimum je pri $\alpha = 0.2$ v X = -2, pri
#' $\alpha = 0.5$ v X = -0.5 a pri $\alpha = 1$ v X = 0.

#'
#'# 3. Miery korelacie
round(miery, 3)
#' Pri $\alpha = 0$ (linearny vztah) su Pearson (0.972), Spearman (0.973),
#' dCor (0.968) aj MIC (0.958) blizko 1. Kendallovo $\tau$ je 0.853. Kendall
#' pocita suhlasne a nesuhlasne pary a ma inu skalu, preto je mensi ako
#' Spearman pri vsetkych $\alpha$ okrem $\alpha = 1$, kde su oba skoro 0.
#'
#' - Pearson klesa z 0.972 na 0.010. Meria len linearnu zavislost.
#'   Kovariancia X a $X^2$ je priblizne 0, lebo X je symetricke okolo 0
#'   (kladne a zaporne X dava rovnake $X^2$). K Pearsonovi prispieva len
#'   linearna cast $(1-\alpha)X$, parabola len zvacsi disperziu Y. Pri
#'   $\alpha = 1$ je Pearson 0.010, hoci Y skoro presne zavisi od X.
#' - Spearman (0.973 az 0.042) a Kendall (0.853 az 0.043) meraju monotonnu
#'   zavislost a pracuju s poradiami. Do $\alpha = 0.1$ je vztah rastuci
#'   a su vysoko. Od $\alpha = 0.2$ vztah nie je monotonny a rychlo klesaju.
#'   Pri parabole Y na lavej strane klesa a na pravej rastie, suhlasne
#'   a nesuhlasne pary sa vyrusia a oba koeficienty su takmer 0.
#' - dCor klesa z 0.968 na 0.484, ale od $\alpha = 0.8$ sa ustali okolo
#'   0.49 a k nule nejde. dCor je 0 len pri nezavislych datach, preto
#'   zavislost odhali aj pri parabole. Hodnotu 1 ma len pri linearnom
#'   vztahu, preto pri parabole nie je blizko 1.
#' - MIC je od zaciatku do konca vysoko (0.835 az 1.000). Meria, ako dobre
#'   Y zavisi od X pri akomkolvek tvare vztahu. Najmensie je pri
#'   $\alpha = 0.3$ a 0.4 (0.837 a 0.835). Vtedy je lava vetva grafu plocha,
#'   Y sa tam s X skoro nemeni a zmena Y je porovnatelna so sumom. Pri
#'   $\alpha = 1$ ma Y rozsah priblizne od -3.5 do 6, vacsi ako pri
#'   $\alpha = 0$ (od -3 do 3), sum je preto relativne mensi a MIC je 1.
#'
#' Na seminari sme pocitali rozdiel MIC a absolutnej hodnoty Pearsonovho
#' koeficientu. Ked je rozdiel blizko 0, zavislost je linearna, ked je velky,
#' zavislost je nelinearna.
round(miery$MIC - abs(miery$Pearson), 3)
#' Do $\alpha = 0.3$ je rozdiel najviac 0.048, zavislost je skoro
#' linearna. Od $\alpha = 0.4$ rastie (0.176, 0.361, ...) az na 0.990 pri
#' $\alpha = 1$, zavislost je silna a nelinearna.

#'
#'# 4. Graf 2 - vyvoj koeficientov
#'
#' Pre ggplot potrebujeme miery v dlhom formate: jeden stlpec je $\alpha$,
#' druhy nazov miery a treti jej hodnota.
krivky <- data.frame(alpha = rep(alpha, 5),
                     miera = rep(c("Pearson", "Spearman", "Kendall", "dCor", "MIC"),
                                 each = 11),
                     hodnota = c(miery$Pearson, miery$Spearman, miery$Kendall,
                                 miery$dCor, miery$MIC))
ggplot(krivky, aes(x = alpha, y = hodnota, color = miera)) +
  geom_line() +
  geom_point() +
  labs(title = "Vyvoj mier korelacie v zavislosti od alpha",
       x = "alpha", y = "hodnota miery") +
  theme_minimal()
#' Graf ukazuje dve skupiny mier. Pearson, Spearman a Kendall klesaju
#' s rastucim $\alpha$ skoro az na 0, lebo meraju len linearnu alebo
#' monotonnu zavislost. dCor klesa pomalsie a zastavi sa okolo 0.49. MIC
#' klesne len po $\alpha = 0.4$ (0.835) a potom rastie (0.995 pri
#' $\alpha = 0.8$) az na 1. Pri $\alpha$ do
#' 0.2 su vsetky miery okrem Kendalla skoro rovnake, rozdiely medzi nimi
#' vzniknu, az ked vztah prestane byt linearny.

#'
#'# 5. Zaver
#'
#' - Pri linearnom vztahu ($\alpha = 0$) davaju vsetky miery hodnotu
#'   blizko 1 (Kendall 0.85, ostatne 0.96 az 0.97).
#' - Pearson meria len linearnu zavislost. Pri symetrickej parabole je 0.010,
#'   hoci Y zavisi od X skoro presne. Nulovy Pearson neznamena nezavislost.
#' - Spearman a Kendall meraju monotonnu zavislost. Od $\alpha = 0.2$ vztah
#'   nie je monotonny a pri parabole su oba skoro 0 (0.042 a 0.043).
#' - dCor zavislost odhali pri kazdom $\alpha$, pri parabole je 0.48.
#' - MIC odhali aj nelinearnu zavislost, pri parabole je 1. Najmensie je
#'   pri prechodnom tvare ($\alpha = 0.4$, 0.835).
#' - Rozdiel MIC - |Pearson| rastie z -0.014 na 0.990 a ukazuje, ako
#'   nelinearny je vztah.
