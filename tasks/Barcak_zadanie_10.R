#' ---
#' title: "Zadanie 10: Analyza medikacnych chyb z praxe"
#' author: "Jozef Barčák"
#' output: html_document
#' ---
#'
#' Cielom je vyhodnotit dotaznik o medikacnych chybach, najst najcastejsie
#' problemy a rozdiely podla profilu respondentov a pracoviska, vysvetlit
#' hlavne priciny chyb a vyvodit zavery pre prax. Testy robime na hladine
#' vyznamnosti $\alpha = 0.05$.
#'
#' Skala odpovedi je 1 az 5, kde **1 = uplne suhlasim** a **5 = uplne
#' nesuhlasim**. Nizsie cislo teda znamena, ze respondent problem potvrdzuje.

#+ message = FALSE
library(readxl)
library(psych)
library(RColorBrewer)
library(corrplot)
library(dunn.test)
library(vcd)

#'
#'# 1. Data
data <- read_xlsx("medikacne_chyby.xlsx")
str(data)
head(data)
sum(is.na(data))
#' Mame 139 respondentov a 21 stlpcov, chybajuce hodnoty nie su. Prvych 5
#' stlpcov je profil respondenta (vek, prax, vzdelanie, pracovisko,
#' oddelenie), 15 stlpcov su hodnotenia na skale 1 az 5 a otazka 10 je
#' textova (komu respondent chybu hlasi, mozne viac odpovedi).
#'
#' Volne napisane (otvorene) odpovede v subore nie su. Kvalitativnu cast
#' preto tvori otazka 10 a vzdelanie, kde respondent vyberal z ponuknutych
#' moznosti.
#'
#' Nazvy stlpcov su cele otazky, premenujeme ich na kratke.
names(data) <- c("vek", "prax", "vzdelanie", "pracovisko", "oddelenie",
                 "q1", "q2", "q3", "q4", "q5", "q6", "q7", "q8", "q9", "q10",
                 "q11", "q12", "q13", "q14", "q15", "q16")
#' Otazky:
#'
#' - q1 nazvy liekov su velmi podobne
#' - q2 pokyny lekara nie su jednoznacne jasne
#' - q3 namiesto celych nazvov liekov sa pouzivaju skratky
#' - q4 namiesto pisomnych pokynov sa podaju pokyny iba ustne
#' - q5 casto sa menia originalne lieky za genericke
#' - q6 informacie o liekoch sa tazko vyhladavaju
#' - q7 chybaju informacie, co robit, ak sa liek poda neskor alebo sa zabudne
#' - q8 lieky nie je mozne podavat v planovanom case
#' - q9 sestry nie su nalezite informovane o alergiach pacienta
#' - q10 komu hlasite medikacne pochybenie (text)
#' - q11 pochybenia pri podavani lieku nie su jasne definovane
#' - q12 chyba nie je dostatocne zavazna na to, aby bola nahlasena
#' - q13 obavy z obvinenia v dosledku chyby v liecbe
#' - q14 strach z pokarhania zo strany lekara alebo nadriadeneho
#' - q15 obavy z nepriaznivych dosledkov hlasenia pochybenia
#' - q16 prilis velky doraz na pochybenia ako meradlo kvality starostlivosti
#'
#' Otazky q1 az q9 su **priciny chyb**, otazky q11 az q16 su **bariery
#' hlasenia chyb**.

#'
#'# 2. Profil respondentov
#'
#' Skupiny praxe zoradime podla poctu rokov. Vekova skupina 65 rokov a viac
#' ma len 2 respondentov, spojime ju so skupinou 55-64. Psychiatria (7)
#' a dlhodoba starostlivost (3) maju malo respondentov, spojime ich do
#' skupiny "ostatne". Chirurgicke a internisticke discipliny skratime na
#' "chirurgia" a "interna", aby boli nazvy citatelne v grafoch.
data$prax <- factor(data$prax, levels = c("< 5 rokov", "6-15 rokov",
                                          "16-25 rokov", "26-35 rokov",
                                          "35 rokov <"))
data$vek <- ifelse(data$vek == "55-64 rokov" | data$vek == "65 rokov <",
                   "55 a viac", data$vek)
data$oddelenie <- ifelse(data$oddelenie == "psychatria" |
                           data$oddelenie == "dlhodobá starostlivosť",
                         "ostatne", data$oddelenie)
data$oddelenie <- ifelse(data$oddelenie == "chirurgické disciplíny",
                         "chirurgia", data$oddelenie)
data$oddelenie <- ifelse(data$oddelenie == "internistické disciplíny",
                         "interna", data$oddelenie)
table(data$vek)
table(data$prax)
table(data$pracovisko)
table(data$oddelenie)
table(data$oddelenie, data$pracovisko)
#+ fig.width = 10, fig.height = 7
par(mfrow = c(2, 2))
barplot(table(data$vek), col = "lightblue", main = "Vek",
        xlab = "vekova skupina", ylab = "pocet", cex.names = 0.7)
barplot(table(data$prax), col = "lightblue", main = "Dlzka praxe",
        xlab = "prax", ylab = "pocet", cex.names = 0.7)
barplot(table(data$pracovisko), col = "lightblue", main = "Pracovisko",
        xlab = "pracovisko", ylab = "pocet", cex.names = 0.7)
barplot(table(data$oddelenie), col = "lightblue", main = "Typ oddelenia",
        xlab = "oddelenie", ylab = "pocet", cex.names = 0.7)
par(mfrow = c(1, 1))
#' Najviac respondentov je vo veku 45-54 rokov (52) a ma prax 16-25 rokov
#' (37) alebo 26-35 rokov (35). Iba 16 respondentov ma prax kratsiu ako
#' 5 rokov. Na oddeleni alebo klinike pracuje 116 respondentov, na
#' ambulancii 23. Polovica respondentov je z chirurgickych disciplin (73),
#' dalej internisticke discipliny (32) a KAIM (24).
#'
#' Vzdelanie je otazka s viacerymi odpovedami. Zistime, ci respondent ma
#' vysokoskolske vzdelanie (lubovolny stupen VS) a specializaciu.
data$vs <- grepl("VŠ", data$vzdelanie)
data$specializacia <- grepl("Špecializácia", data$vzdelanie)
table(data$vs)
table(data$specializacia)
#' Vysokoskolske vzdelanie ma 87 respondentov (63 %), specializaciu
#' v osetrovatelskom odbore 67 respondentov (48 %).

#'
#'# 3. Hodnotenie situacii (kvantitativna cast)
l <- data[, c("q1", "q2", "q3", "q4", "q5", "q6", "q7", "q8", "q9",
              "q11", "q12", "q13", "q14", "q15", "q16")]
describe(l)
#' Priemery su od 2.09 (q5) do 3.58 (q6), mediany su 2, 3 alebo 4.
#' Priemer pri skale 1 az 5 je len orientacny, preto spocitame aj pocty
#' odpovedi pre kazdu otazku.
m <- rbind(q1 = table(l$q1), q2 = table(l$q2), q3 = table(l$q3),
           q4 = table(l$q4), q5 = table(l$q5), q6 = table(l$q6),
           q7 = table(l$q7), q8 = table(l$q8), q9 = table(l$q9),
           q11 = table(l$q11), q12 = table(l$q12), q13 = table(l$q13),
           q14 = table(l$q14), q15 = table(l$q15), q16 = table(l$q16))
m
barplot(t(m), horiz = T, las = 1, col = brewer.pal(5, "RdYlGn"),
        legend = T, xlim = c(0, 175),
        main = "Odpovede (1 = suhlasim, 5 = nesuhlasim)",
        xlab = "pocet respondentov", ylab = "otazka")
#' Podiel respondentov v %, ktori s tvrdenim suhlasia (odpoved 1 alebo 2)
#' a ktori nesuhlasia (odpoved 4 alebo 5):
suhlas <- (m[, 1] + m[, 2]) / 139 * 100
nesuhlas <- (m[, 4] + m[, 5]) / 139 * 100
sort(round(suhlas, 1), decreasing = T)
sort(round(nesuhlas, 1), decreasing = T)
#' Najcastejsie problemy (najviac suhlasu):
#'
#' - q5 zamena originalnych liekov za genericke: 67.6 % suhlasi, len
#'   12.2 % nesuhlasi
#' - q4 ustne pokyny namiesto pisomnych: 52.5 %
#' - q1 podobne nazvy liekov: 48.9 %
#' - q2 nejasne pokyny lekara: 46.8 %
#'
#' Najmenej respondentov suhlasi s q6 (informacie o liekoch sa tazko
#' hladaju, 20.1 %), q8 (lieky nie je mozne podat v case, 23.0 %) a q9
#' (sestry nie su informovane o alergiach, 23.7 %). S tymito tvrdeniami
#' vacsina nesuhlasi (59.7 %, 54.0 % a 58.3 %), tieto oblasti teda
#' respondenti za velky problem nepovazuju.
#'
#' Pri barierach hlasenia (q11 az q16) su odpovede rozlozene, suhlasi 30.9 %
#' az 38.8 %. Najviac suhlasu ma q12 "chyba nie je dost zavazna" (38.8 %)
#' a q13 "obavy z obvinenia" (38.1 %). So strachom z pokarhania (q14)
#' suhlasi 35.3 %, nesuhlasi 44.6 %.

#'
#'# 4. Suvislosti medzi otazkami
#'
#' Odpovede su poradove (1 az 5), preto pouzijeme Spearmanov korelacny
#' koeficient.
kk <- cor(l, method = "spearman")
round(kk, 2)
corrplot.mixed(kk, number.cex = 0.6, tl.cex = 0.7)
#' - Najsilnejsie spolu suvisia obavy pri hlaseni: q14 strach z pokarhania
#'   a q15 obavy z dosledkov (0.67), q13 obvinenie a q14 (0.61), q16 s q14
#'   a q15 (0.53), q13 s q15 (0.48) a q16 (0.40). Kto sa boji obvinenia,
#'   boji sa aj pokarhania a dosledkov.
#' - q8 cas podania a q9 alergie (0.49), teda organizacia prace na oddeleni.
#' - q1 podobne nazvy a q2 nejasne pokyny (0.41), q7 chybajuce informacie pri
#'   oneskorenom podani a q11 nejasna definicia pochybenia (0.41).
#' - Ostatne korelacie su slabe (najviac 0.37).
#'
#' Z otazok vytvorime dve skore, priemer odpovedi za respondenta:
#' **priciny** (q1 az q9) a **bariery** (q11 az q16). Nizsie skore znamena
#' vacsi suhlas s problemami.
data$priciny <- (data$q1 + data$q2 + data$q3 + data$q4 + data$q5 + data$q6 +
                   data$q7 + data$q8 + data$q9) / 9
data$bariery <- (data$q11 + data$q12 + data$q13 + data$q14 + data$q15 +
                   data$q16) / 6
summary(data$priciny)
summary(data$bariery)
#+ warning = FALSE
cor.test(data$priciny, data$bariery, method = "spearman")
#' Obe skore maju median 3, priemer 3.01 a 2.96, respondenti su v priemere
#' neutralni. $H_0$: $\rho = 0$. p-hodnota < 0.05, zamietame $H_0$.
#' Korelacia je 0.43, kto vidi viac pricin chyb, vidi aj viac barier
#' hlasenia.

#'
#'# 5. Rozdiely podla profilu a pracoviska
#'
#' Odpovede su poradove a maju len 5 hodnot, preto pouzijeme neparametricke
#' testy: dvojvyberovy Wilcoxonov test pre dve skupiny a Kruskal-Wallisov
#' test pre viac skupin. $H_0$: rozdelenie odpovedi je vo vsetkych
#' skupinach rovnake.
#'
#' **Skore pricin a bariery podla profilu**
#+ fig.width = 10, fig.height = 5
par(mfrow = c(1, 2))
boxplot(data$priciny ~ data$oddelenie, col = brewer.pal(4, "Pastel1"),
        main = "Priciny podla oddelenia", xlab = "oddelenie",
        ylab = "skore pricin", cex.axis = 0.6)
boxplot(data$bariery ~ data$oddelenie, col = brewer.pal(4, "Pastel1"),
        main = "Bariery podla oddelenia", xlab = "oddelenie",
        ylab = "skore bariery", cex.axis = 0.6)
par(mfrow = c(1, 1))
#+ warning = FALSE
wilcox.test(data$priciny ~ data$pracovisko)
wilcox.test(data$bariery ~ data$pracovisko)
kruskal.test(data$priciny, data$oddelenie)
kruskal.test(data$bariery, data$oddelenie)
kruskal.test(data$priciny, data$vek)
kruskal.test(data$bariery, data$vek)
kruskal.test(data$priciny, data$prax)
kruskal.test(data$bariery, data$prax)
wilcox.test(data$priciny ~ data$vs)
wilcox.test(data$bariery ~ data$vs)
#' Vsetky p-hodnoty su nad 0.05 (od 0.17 po 0.83). Celkove skore pricin
#' ani bariery sa nelisi podla pracoviska, oddelenia, veku, praxe ani
#' vzdelania. Rozdiel medzi skupinami sme nepreukazali, problemy vnimaju
#' respondenti podobne.
#'
#' **Jednotlive otazky podla pracoviska a oddelenia**
#'
#' Rozdiely mozu byt pri jednotlivych otazkach. Pre kazdu otazku vypiseme
#' p-hodnotu testu.
#+ warning = FALSE
for (q in names(l)) {
  print(paste(q, round(wilcox.test(l[[q]] ~ data$pracovisko)$p.value, 4)))
}
tapply(data$q9, data$pracovisko, mean)
tapply(data$q13, data$pracovisko, mean)
#' Podla pracoviska sa lisia len q9 (p = 0.024) a q13 (p = 0.039).
#' Na ambulancii su priemery nizsie: q9 alergie 3.00 oproti 3.66 na
#' oddeleni, q13 obavy z obvinenia 2.43 oproti 3.04. Sestry na ambulancii
#' castejsie uvadzaju, ze nemaju informacie o alergiach pacienta a viac sa
#' obavaju obvinenia.
for (q in names(l)) {
  print(paste(q, round(kruskal.test(l[[q]], data$oddelenie)$p.value, 4)))
}
#' Podla oddelenia sa lisia q1 podobne nazvy (p = 0.035) a q4 ustne pokyny
#' (p = 0.010).
tapply(data$q4, data$oddelenie, mean)
tapply(data$q1, data$oddelenie, mean)
boxplot(data$q4 ~ data$oddelenie, col = brewer.pal(4, "Pastel1"),
        main = "Ustne pokyny namiesto pisomnych (q4)", xlab = "oddelenie",
        ylab = "odpoved (1 = suhlasim)", cex.axis = 0.6)
dunn.test(data$q4, data$oddelenie, label = T, altp = T, list = T)
dunn.test(data$q1, data$oddelenie, label = T, altp = T, list = T)
#' - Ustne pokyny (q4) su najvacsi problem na KAIM (priemer 2.04)
#'   a internistickych disciplinach (2.38), na chirurgii je priemer 3.03.
#'   Dunnov test potvrdil rozdiel KAIM a chirurgia (p = 0.003)
#'   a internisticke discipliny a chirurgia (p = 0.028).
#' - Podobne nazvy liekov (q1) su najvacsi problem na internistickych
#'   disciplinach (2.25). Dunnov test ukazal rozdiel oproti chirurgii
#'   (p = 0.009) a skupine ostatne (p = 0.025).

#'
#'# 6. Hlasenie chyb (kvalitativna cast)
#'
#' Otazka 10 je textova s moznostou viacerych odpovedi. Spocitame, kolkokrat
#' sa kazda odpoved vyskytla.
table(data$q10)
sum(grepl("Nadriadený", data$q10))
sum(grepl("Nehlásim", data$q10))
sum(grepl("Lekáreň", data$q10))
sum(grepl("ŠÚKL", data$q10))
sum(grepl("Držiteľ", data$q10))
#' Nadriadenemu chybu hlasi 113 respondentov (81 %). Lekarni hlasi 8,
#' SUKL 5 a drzitelovi registracie lieku 4 respondenti. Moznost "Nehlasim"
#' zvolilo 20 respondentov (14 %), z toho 4 zaroven uviedli nadriadeneho,
#' teda hlasia len niekedy. Hlasenie mimo pracoviska (SUKL, lekaren,
#' drzitel registracie) je zriedkave.
data$nehlasi <- grepl("Nehlásim", data$q10)
#'
#' **Kto nehlasi?**
table(data$prax, data$nehlasi)
assocstats(table(data$prax, data$nehlasi))
set.seed(128090)
chisq.test(table(data$prax, data$nehlasi), simulate.p.value = T)
#' $H_0$: hlasenie nezavisi od dlzky praxe. Pearsonov test ma p-hodnotu
#' 0.031, Cramerovo V je 0.28 (slaba az stredna zavislost). V skupine
#' "nehlasi" je malo respondentov, teoreticke pocetnosti su pod 5, preto
#' p-hodnotu overime simulaciou. Simulovana p-hodnota je 0.028,
#' zamietame $H_0$. Nehlasi 5 zo 16 respondentov s praxou do 5 rokov (31 %)
#' a 6 z 25 s praxou 6-15 rokov (24 %), ale len 2 z 37 a 2 z 35 v skupinach
#' 16-25 a 26-35 rokov (asi 5 %). V skupine nad 35 rokov nehlasi znova viac,
#' 5 z 26 (19 %). Najviac nehlasia respondenti s praxou do 15 rokov.
assocstats(table(data$pracovisko, data$nehlasi))
assocstats(table(data$oddelenie, data$nehlasi))
assocstats(table(data$vek, data$nehlasi))
assocstats(table(data$vs, data$nehlasi))
#' Od pracoviska, oddelenia, veku a vzdelania hlasenie nezavisi (p-hodnoty
#' 0.84, 0.48, 0.65, 0.80, Cramerovo V najviac 0.13).
#'
#' **Preco nehlasia?** Porovname odpovede tych, co nehlasia, s ostatnymi.
boxplot(data$bariery ~ data$nehlasi, col = c("lightblue", "salmon"),
        names = c("hlasi", "nehlasi"), main = "Bariery hlasenia",
        xlab = "hlasenie chyb", ylab = "skore bariery (1 = suhlasim)")
#+ warning = FALSE
wilcox.test(data$bariery ~ data$nehlasi)
wilcox.test(data$priciny ~ data$nehlasi)
tapply(data$bariery, data$nehlasi, mean)
#' Skore bariery je u tych, co nehlasia, vyrazne nizsie (priemer 2.49 oproti
#' 3.04), p-hodnota 0.002, zamietame $H_0$. Pri skore pricin rozdiel nie je
#' (p = 0.32). Nehlasenie teda suvisi s postojmi k hlaseniu, nie s tym,
#' ako respondenti vidia situaciu na pracovisku.
#+ warning = FALSE
for (q in c("q11", "q12", "q13", "q14", "q15", "q16")) {
  print(paste(q, round(wilcox.test(l[[q]] ~ data$nehlasi)$p.value, 4)))
}
tapply(data$q12, data$nehlasi, mean)
tapply(data$q15, data$nehlasi, mean)
tapply(data$q14, data$nehlasi, mean)
tapply(data$q16, data$nehlasi, mean)
#' Rozdiel je pri styroch otazkach:
#'
#' - q12 chyba nie je dost zavazna: 2.15 oproti 3.03 (p = 0.002)
#' - q15 obavy z dosledkov hlasenia: 2.40 oproti 3.17 (p = 0.010)
#' - q16 prilis velky doraz na chyby: 2.40 oproti 3.01 (p = 0.029)
#' - q14 strach z pokarhania: 2.60 oproti 3.19 (p = 0.046)
#'
#' Pri q11 a q13 rozdiel nie je. Kto nehlasi, povazuje chybu za malu
#' a boji sa dosledkov a pokarhania.

#'
#'# 7. Podstata a priciny medikacnych chyb
#'
#' - **Lieky a ich nazvy.** Najcastejsie potvrdzovany problem je zamena
#'   originalnych liekov za genericke (67.6 % suhlasi) a podobne nazvy liekov
#'   (48.9 %). Tieto dve otazky spolu suvisia (0.32). Ten isty liek ma rozne
#'   nazvy a rozne lieky maju podobne nazvy, co vedie k zamene.
#' - **Komunikacia lekar a sestra.** Ustne pokyny namiesto pisomnych
#'   (52.5 %) a nejasne pokyny lekara (46.8 %). Ustne pokyny su najvacsi
#'   problem na KAIM a internistickych oddeleniach. Skratky namiesto nazvov
#'   (q3) potvrdzuje 35.3 %.
#' - **Kultura hlasenia.** Takmer kazdy siedmy respondent (20 zo 139) chyby
#'   nehlasi. Su to hlavne zamestnanci s praxou do 15 rokov. Nehlasia, lebo
#'   povazuju chybu za nezavaznu a boja sa dosledkov a pokarhania. Obavy
#'   z obvinenia, pokarhania a dosledkov spolu stredne az silno suvisia
#'   (0.48 az 0.67).
#' - **Co problem nie je.** Dostupnost informacii o liekoch (q6), podanie
#'   v planovanom case (q8) a informacie o alergiach (q9) vacsina
#'   respondentov za problem nepovazuje. Pri alergiach je vynimkou
#'   ambulancia, kde je problem vacsi ako na oddeleni.
#' - Rozdiel v celkovom vnimani problemov podla veku, praxe, vzdelania ani
#'   pracoviska sme nepreukazali. Priciny teda nie su vazane na urcitu
#'   skupinu zamestnancov, suvisia skor s organizaciou prace.

#'
#'# 8. Dosledky pre prax
#'
#' - Pri zamene za genericky liek vzdy porovnat ucinnu latku a davku,
#'   na oddeleni mat zoznam generickych nahrad a liekov s podobnymi nazvami.
#' - Ordinacie zapisovat pisomne (alebo do systemu), ustny pokyn len v akutnej
#'   situacii a hned ho dopisat. Plati to hlavne pre KAIM a internu.
#' - Nepouzivat skratky nazvov liekov a pri nejasnom pokyne sa vzdy
#'   doptat lekara.
#' - Na ambulanciach zlepsit predavanie informacii o alergiach pacienta.
#' - Zaviest nerepresivne (anonymne) hlasenie chyb, hlasit aj male chyby
#'   a chyby, ktore pacientovi neublizili. Chybu riesit ako problem systemu,
#'   nie ako vinu jednotlivca.
#' - Zamestnancov s kratsou praxou (do 15 rokov) zaskolit, co je medikacna chyba
#'   a ako ju hlasit, lebo prave oni najcastejsie nehlasia.

#'
#'# 9. Zaver
#'
#' - Analyzovali sme 139 respondentov, vacsina pracuje na oddeleni (116),
#'   najviac na chirurgii (73).
#' - Najcastejsie problemy su zamena za genericke lieky (67.6 % suhlasi),
#'   ustne pokyny (52.5 %), podobne nazvy liekov (48.9 %) a nejasne pokyny
#'   lekara (46.8 %).
#' - Skore pricin ani bariery sa nelisi podla veku, praxe, vzdelania,
#'   pracoviska ani oddelenia (vsetky p > 0.05).
#' - Ustne pokyny su vacsi problem na KAIM a internistickych oddeleniach
#'   ako na chirurgii (Dunnov test p = 0.003 a 0.028). Na ambulanciach je
#'   vacsi problem informovanost o alergiach (p = 0.024).
#' - Nadriadenemu hlasi chybu 81 % respondentov, 20 respondentov (14 %)
#'   nehlasi. Nehlasenie suvisi s dlzkou praxe (simulovana p = 0.028,
#'   Cramerovo V 0.28), najviac nehlasia respondenti s praxou do 15 rokov.
#' - Ti, co nehlasia, viac suhlasia s barierami (skore 2.49 oproti 3.04,
#'   p = 0.002), hlavne ze chyba nie je dost zavazna a s obavami z dosledkov.
