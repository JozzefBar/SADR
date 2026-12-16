#' ---
#' title: "Uvod do R"
#' author: "Jozef Barčák"
#' ---
#'
#' Adresar mozno nastavit aj v Session - Set Working Directory
getwd() # pracovny adresar
dir() # subory
list.files()

#'# Matematicke operacie a funkcie
2+3
2/3
14 %% 3 # zvysok po deleni
14 %/% 3 # celociselne delenie
2^3
sqrt(9)
abs(-9)
# Logaritmy
log(10) # prirodzeny logaritmus
log10(10) # desiatkovy
log(10, base=2)
log(0) # limita, ak ide zratat
log(-1) # NaNs nie je definovana
#' Exponencialna f.
exp(1)
#' vkladanie do premennej, klavesova skratka Alt -
a <- 5
a
#' Faktorial a kombinacne cisla
factorial(5)
choose(5,2)

#'# Datove typy objektov
#'
#' typ double - dva podtypy, integer 5L, numeric 5
b <- 5L
c <- 5
class(b)
class(c)
#' Zmena na iny typ
as.integer(c)
#' Komplexne cisla
d <- 2+3i
class(d)
#' Logicke hodnoty
5>7
5<7
5==7
5!=7

#'# Datove struktury a vektory
v1 <- c(2,3,4) # vektor
class(v1)
v2 <- c(1,0,-1)
#' scitanie, delenie po zlozkach
v1+v2
v1/v2
#' aj pre vektory nerovnakej dlzky
v3 <- c(3,2)
v1+v3
#' funkcne hodnoty v kazdom bode vektora
log(v1)
cos(v1)
cos(v1*pi)
#' dlzka, sucet, sucin, kumulovany sucet
length(v1)
sum(v1)
cumsum(v1)
prod(v1)
#' Vektory ako postupnosti cisiel
1:10 # postupnost od prveho po posledny
10:1
seq(from=1, to=15, by=2) # s krokom 2
#' v1 opakujem 4x
rep(v1, times=4)
#' kazdy prvok 2x
rep(v1, each=2)
#' volba opakovania prvkov
rep(v1, times=c(2,3,4))
rm(v3)

#'# Matice
v3 <- 1:12
A <- matrix(v3,3,4)
A
B <- matrix(v3,3,4,byrow=T)
B
cbind(A,B) # spajanie po stlpcoch
rbind(A,B) # spajanie po riadkoch

#'# Datove tabulky a zoznamy, data.frame, tibble
#'
#' Tabulka typu data.frame. Nasa tabulka - student - meno, vek,
#' stud. smer, body z pisomky
meno <- c("Jan","Iva","Eva","Oto","Ivo")
vek <- c(18,20,21,22,19)
studenti <- data.frame(meno,vek)
studenti
class(studenti)
studenti$body <- c(10,12,15,0,20)
studenti
studenti$studium <- factor(c(1,1,0,0,1), labels=c("iss","umint"))
studenti
studenti$pohlavie <- c("m","z","z","m","m")
str(studenti)
write.csv(studenti, "export_studenti.csv", row.names = F)
#' instalujeme writexl, kniznice, ktore este neboli pouzite, sa vzdy
#' najprv instaluju
library(writexl)
write_xlsx(studenti, "export_studenti.xlsx")
#' Filtrovanie cez prikaz subset, podmnoziny, len zeny, len umint
zeny <- subset(studenti, studenti$pohlavie=="z")
zeny
umint <- subset(studenti, studenti$studium=="umint")
umint
#' zeny a umint, zeny alebo umint
z_umint <- subset(studenti, studenti$pohlavie=="z" & studenti$studium=="umint")
z_umint1 <- subset(studenti, studenti$pohlavie=="z" | studenti$studium=="umint")
z_umint1
#' Datova tabulka typu tibble
library(tibble)
st <- tibble(x=1:5, y=studenti$meno, z=studenti$vek)
st
str(studenti)
st1 <- as_tibble(studenti)
st1

#'# Import dat
#'
#' Data csv a xlsx
diabetes <- read.csv("data/diabetes.csv")
str(diabetes)
View(diabetes)
library(readxl)
data <- read_xlsx("data/data_vyuka.xlsx")
str(data)
View(data)

#'# Statisticka definicia pravdepodobnosti
#'
#' 10x hadzem kockou, pozrieme ako padali hody, vieme, ze
#' pravdepodobnost je 1/6 jeden konkretny hod
hod <- sample(1:6, size=10, replace=TRUE)
hod
table(hod)
prop.table(table(hod))
1/6
hist(hod)

for (n in c(10,100, 1000, 10000, 100000)) {
  print(prop.table(table(sample(1:6, size = n, replace = TRUE))))
}

#'# Jednoduche grafy
plot(sin, from = -2*pi, to = 2*pi, xlab='os x', ylab='funkcia sinus')
#' Histogram a krabicovy graf
hist(data$mprij)
boxplot(data$mprij)
boxplot(data$mprij, horizontal = T)
boxplot(data$mprij~data$pohlavie, horizontal = T)
