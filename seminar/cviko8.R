#' ---
#' title: "Korelačná analýza"
#' author: "Jozef Barčák"
#' ---
#'# Korelacna analyza
#'
#' Pracujeme s dvojrozmernym (viacrozmernym) suborom dat.
#' Uloha: zistit, ci koreluju, t.j. ovplyvnuju sa. Ako silno
#' a akym vztahom (linearnym, nelinearnym)
#'
library(latexpdf)
#' Priklad prednaska: Testujeme algoritmus na spracovanie
#' obrazu. Chceme zistit, ci existuje korelacia
#' medzi velkostou vstupneho suboru (x) a casom potrebnym
#' na vypocet (y)
x <- c(1,2,4,5,8)
y <- c(10,12,15,18,25)
#' Jednorozmerne
c(mean(x),mean(y))
c(var(x),var(y))
#'# Miery linearnej zavislosti
#'
#' Ratame kovarianciu, kym ju ale neznormujeme,
#' tak cislo nevieme interpretovat, ak cov=0,
#' su nekorelovane. Ak pridame predpoklad normality,
#' potom poviem, ze su nezavisle
plot(x,y,type="b",col="blue",pch=16,xlab="velkost",
     ylab="cas")
cov(x,y)
#' Normujeme, teda kovarianciu delime $\sqrt{D(X).D(Y)}$
#' Vysledom je cislo medzi -1 a 1. Zratali sme Pearsonov
#' korelacny koeficient $\rho$
#' Nevyhody: silne citlivy na vybocujuce hodnoty,
#' vyzaduje homogenitu suboru, odhaluje iba linearne
#'  zavislosti
cor(x,y)
#' Prikaz umoznuje ratat aj ine koeficienty, Spearmanovo
#' $\rho$ zalozene na porovnani poradi, Kendalovo $\tau$
#' zalozene na pocitani suhlasnych a nesuhlasnych
#' parov. Nie su citlive na odlahle hodnoty. Odhaluje
#' monotonne zavislosti
cor(x,y,method="kendall")
cor(x,y,method="spearman")
#' Este zobrazenie priamky s korelacnym koeficientom a
#' p-hodnotou pre test nulovosti korelacneho koef.
data1 <- data.frame(x,y)
library(ggplot2)
library(ggpubr)
ggscatter(data1,x="x",y="y",add="reg.line",
          conf.int=T,cor.coef=T,cor.method = "pearson")
#' p hodnota je pre test nulovosti korelacneho koef.,
#' ak testujeme Pearsonov, tak musime overit normalitu
#' dvojrozmerneho vektora
library(mvnormtest)
data <- rbind(x,y)
mshapiro.test(data)
#' Kedze p-hodnota>0.05, nezamietam hypotezu o normalite.
#' Mozeme testovat nulovost korelacneho koef.
#' $$H_0 \quad \rho=0 \qquad H_1\quad \rho\neq 0$$
cor.test(x,y)
#' Zamietame hypotezu o nulovosti korel. koef.
cor.test(x,y,method="kendall")
#'# Simulacie dat a vypocty korelacnych koef.
#'
#' Simulujeme data nezavisle, linearne zavisle,
#' nelinearne zavisle a pocitame korelacne koeficienty
#'
#' Nezavisle
x_nez <- rnorm(100,2,4)
y_nez <- rnorm(100,1,1)
cor(x_nez,y_nez)
cor(x_nez,y_nez,method="kendall")
cor(x_nez,y_nez,method="spearman")
plot(x_nez,y_nez,col="blue",pch=16,main="Nezavisle data")
#' Pridame este miery pre ine ako linearne zavislosti
library(minerva)
mine(x_nez,y_nez)
mine(x_nez,y_nez)$MIC
library(energy)
dcor(x_nez,y_nez)
#' Pri malych az stredne velkych vzorkach aj pre cisto
#' nahodne data hodnota medzi 0.15-0.25
dcor.test(x_nez,y_nez,R=1000)
#'# Linearna zavislost
x_lin <- 1:100+x_nez
y_lin <- 2+3*x_lin+rnorm(100,2,9)
plot(x_lin,y_lin,col="blue",pch=16,main="Zavisle data")
cor(x_lin,y_lin)
cor(x_lin,y_lin,method="kendall")
mine(x_lin,y_lin)$MIC
#' Zvykne sa odpocitat korelacny koeficient
#' v absolutnej hodnote, aby sme zistili, ci je zavislost
#' linearna (rozdiel~0)
mine(x_lin,y_lin)$MIC-abs(cor(x_lin,y_lin))
#' Podobnu ulohu ma `MIC-R2`
mine(x_lin,y_lin)$`MIC-R2`
dcor(x_lin,y_lin)
#'# Zlozitejsie zavislosti
n <- 200
x_nelin <- runif(n,-10,10)
y_nelin <- x_nelin^2+rnorm(n,0,5)
plot(x_nelin,y_nelin, pch=16,col="orange")
cor(x_nelin,y_nelin)
cor(x_nelin,y_nelin,method="spearman")
cor(x_nelin,y_nelin,method="kendall")
mine(x_nelin,y_nelin)$MIC
dcor(x_nelin,y_nelin)
#'# Korelacna analyza pre viacrozmerny vektor
#'
#' Datovy subor v R mtcars
library(carData)
library(car)
head(mtcars)
data <- mtcars[,c("mpg","disp","hp","drat","wt")]
cov(data)
kk <- cor(data);kk
round(kk,2)
round(cor(data,method = "kendall"),2)
#' velmi uzitocna vizualizacia
#'
library(corrplot)
corrplot.mixed(kk)
#' Uzitocne ine vystupy
library(correlation)
correlation(data)#Pearson
correlation(data,method="distance")
data <- readxl::read_xlsx("data_vyuka.xlsx")
new_data <- na.omit(data)
str(new_data)
pairs(new_data[,c(9:13)],col="steelblue")
data2 <- data.frame(new_data$pohlavie,new_data$vzdelanie,
                    new_data$mprij,new_data$rdovolenka)
library(GGally)
ggpairs(data2,columns=2:4,aes(color=new_data$pohlavie))
#'# Kvalitativne data
#'
#' Pocitame asociacne koeficienty, uvedieme Cramerovo
#' V.
library(vcd)
data_table <- table(pohlavie=new_data$pohlavie,
                    vzdelanie=new_data$vzdelanie)
data_table
assocstats(data_table)
#' Cramerovo V je cislo 0.15, v prospech
#' nezavislosti znakov
