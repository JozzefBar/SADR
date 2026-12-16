#' ---
#' title: "Neparametricke metody"
#' author: "Jozef Barčák"
#' ---
library(latexpdf)

#'# Testy nahodnosti
#'
#' Kniznica randtests
library(randtests)
#' Testujeme nahodnost merani
#' $$H_0 \quad \text{data su nahodne}$$
#' Linka MHD prejde trasu rychlostou 8km/h.
#' Navrhla sa mala zmena trasy. 10 dni meriame priemernu
#' rychlost. Testujte nahodnost merani.
#'
rychlost <- c(7.7,7.8,8.5,7.8,7.9,9,7.5,8.2,9.3,8.1)
#' Graf
#'
plot(rychlost,type="b",xlab = "Index",ylab="Rychlost")
#'# Test serii
runs.test(rychlost,plot=T)
#' Phodnota>0.05, teda nezamietame $H_0$. Data su nahodne.
#' Pozrime ako odpoved je pre rozne alternativy
runs.test(rychlost,alternative = "left.sided")
runs.test(rychlost,alternative = "right.sided")
#'# Test bodov obratu
#'
#' Turning point test, testujeme predosle data
turning.point.test(rychlost)
#' Phodnota>0.05, nezamietame $H_0$.
turning.point.test(rychlost,alternative = "left.sided")
turning.point.test(rychlost,alternative = "right.sided")
#' Ine kniznice obsahuju aj info a vizualizaciu
library(pastecs)
tp <- turnpoints(rychlost)
tp
summary(tp)
plot(rychlost,type="l")
lines(tp)
#'# Ekvivalent k testom o strednej hodnote
#'
#' Uvedieme ekvivalent k t-testom o strednej hodnote,
#' tu je stredna nahradena medianom. Prvy test je
#' znamienkovy test, Sign test. Nekladie ziadne
#' predpoklady na data, test ma malu silu.
#' $$H_0 \quad Me=c \qquad H_1 \quad Me \neq c$$
#' priklad prednaska, kvalita AI modelu
#' $$H_0 \quad Me=7.5 \quad H_1 \quad Me \neq 7.5$$
#'
ai <- c(7.5,6.8,7.2,8.1,7,6.5,7.9,8.5,6.9,
        7.5,7.3,6.6,7.8,6.2,7.4)
boxplot(ai,horizontal=T)
library(moments)
skewness(ai)
library(BSDA)
SIGN.test(ai,md=7.5)
#' Phodnota>0.05, nezamietame $H_0$, kvalita je
#' porovnatelna. V skutocnosti chcem, aby model
#' mal vyssiu kvalitu.
SIGN.test(ai,md=7.5,alternative = "g")
#' nezamietame $H_0$, nepotvrdila sa vyssia kvalita
#'
#'# Jednovyberovy Wilcoxonov
#'
#' Ten vyzaduje symetriu rozdielov data-median, ak su
#' symetricke, tak radsej tento test.
#' Symetriu overujeme vizualne, vypoctom sikmosti.
#' Testom, ktory v skutocnosti testuje normalitu ale
#' na zaklade sikmosti
agostino.test(ai)
#' Phodnota>0.05, nezamietame symetriu, mozeme pouzit Wilcoxonov test.
#' $$H_0 \quad Me=7.5 \quad H_1 \quad Me \neq 7.5$$
wilcox.test(ai,mu=7.5)
#' Phodnota>0.05, nezamietame $H_0$.
#'
#' Sign test aj Wilcoxonov test mozno pouzit aj ako parovy test,
#' data pred a po
pred <- c(87,61,98,90,93,74,83,72,81,75,83)
po <- c(50,45,79,90,88,65,52,79,84,61,52)
boxplot(pred-po)
SIGN.test(pred-po)
#' Nezamietame $H_0$.
agostino.test(pred-po)
wilcox.test(pred-po)
#' Zamietame $H_0$
#'
#'# Dvojvyberovy Wilcoxonov test
#'
#' testujeme viac, nie zhodu medianov (aj ked prakticky
#' toto potrebujeme) ale zhodu rozdeleni.
#' Nie rozdielne vzorky, vizualne overit, boxplot,
#' histogram, hustoty, rovnost disperzii-Levene
#'
#' Priklad prednaska: Test rovnakej kvality
#' vyrobku, ktory vyrabaju dve firmy
firma1<-c(420,560,600,490,550,570,340,480,510,460)
firma2<-c(400,420,580,470,470,500,520,530)
boxplot(firma1,firma2)
par(mfrow=c(1,2))
hist(firma1)
hist(firma2)
qqplot(firma1,firma2)
abline(0,1,col="orange")
#' Niektore testy vyzaduju data v long formate. Jeden
#' stlpec su merania, druhy stlpec zaradenie podla
#' kriteria.
zdruzeny <- data.frame("body"=c(firma1,firma2),
                       "firma"=rep(c(1,2),
                                   times=c(10,8)))
car::leveneTest(zdruzeny$body,zdruzeny$firma)
#' Phodnota>0.05, rovnake disperzie a konecne
#' dvojvyberovy Wilcoxonov test.
wilcox.test(firma1,firma2)
#' Rozdelenia su zhodne, mediany sa zhoduju.
#'  na preopakovanie
ks.test(firma1,firma2)
#'# Kruskal Wallisov test
#'
#' Neparametricka ANOVA, hypoteza je, ze distribucne
#' funkcie sa rovnaju.
#'
#' Priklad z prednasky o pracovnej unave pre rozne
#' prostredia. Data musia byt v long formate
#'
data <- data.frame("unava"=c(7,8,5,9,4,3,6,5,4,2,3,1),
                   "prostredie"=c(rep(1,4),rep(2,5),
                                  rep(3,3)))
boxplot(data$unava~data$prostredie)
kruskal.test(data$unava,data$prostredie)
#' Phodnota<0.05, teda zamietame hypotezu o nulovosti
#' faktora pracovne prostredie.
#' Nasleduju neparametricke post testy
library(dunn.test)
dunn.test(data$unava,data$prostredie,label=T,
          altp=T,list=T)
#'# Friedmanov test
#'
#' Pre zavisle merania  napr jeden objekt v troch
#' roznych casoch
#'
#' Priklad testujeme 6 roznych datasetov na 3 roznych
#' algoritmoch. meraime cas spracovania
#' v sekundach, overte ci je statisticky vyznamny rozdiel
#' v rychlosti algoritmov, long format.
data_long <- data.frame(
  cas = c(12.5, 15.0, 18.2, 11.1, 14.3, 16.5,
          14.1, 16.2, 19.5, 12.8, 15.0, 17.8,
          11.8, 12.1, 15.3, 10.5, 13.0, 14.2),
  algoritmus = rep(c("A", "B", "C"), each = 6),
  dataset = rep(1:6, times = 3)
)
friedman.test(cas~algoritmus|dataset,data=data_long)
#' Zamietame hypotezu o rovnakej rychlosti troch
#' algoritmov. Nasleduju post testy
pairwise.wilcox.test(x=data_long$cas,
                     g=data_long$algoritmus,
                     paired = T)
#' Rozdiely sa nepreukazali aj ked boli indikovane.
#' Skusime Nemenyi post test
library(PMCMRplus)
frdAllPairsNemenyiTest(cas~algoritmus|dataset,data=data_long)
#' tento test preukazal rozdiel medzi B a C
#'
#'# Permutacny test
#'
library(perm)
ttest <- permTS(body~firma,data=zdruzeny,
                method="exact.mc",
                control=permControl(nmc=10000))
ttest
#' p hodnota >0.05 nezamietame hypotezu o rovnosti kvality
#' vyrobkov dvoch firiem.
