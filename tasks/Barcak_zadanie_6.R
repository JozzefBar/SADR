#' ---
#' title: "Zadanie 6: Parametricke, neparametricke a permutacne testy"
#' author: "Jozef Barčák"
#' output: html_document
#' ---
#'
#' Cielom je porovnat, ako sa spravaju jednovyberove a dvojvyberove testy
#' z troch skupin metod pri roznych velkostiach vzoriek a pri poruseni
#' normality:
#'
#' - parametricke: jednovyberovy a dvojvyberovy t-test,
#' - neparametricke: jednovyberovy Wilcoxonov test a Mann-Whitney U test
#'   (dvojvyberovy Wilcoxonov test),
#' - permutacne: sign-flipping permutacny test a dvojvyberovy permutacny
#'   test, oba s 10 000 iteraciami.
#'
#' Hladina vyznamnosti je $\alpha = 0.05$, $H_0$ zamietame, ked je
#' p-hodnota mensia ako 0.05.

#+ message = FALSE
library(moments)
library(perm)

#'
#'# 1. Postup
#'
#' Data generujeme zo styroch scenarov:
#'
#' 1. normalne rozdelenie, n = 10,
#' 2. silne sikme exponencialne rozdelenie, n = 12,
#' 3. rovnake exponencialne rozdelenie, n = 250,
#' 4. normalne rozdelenie s 5 % kontaminaciou odlahlymi hodnotami, n = 40.
#'    Z 40 hodnot je 38 z $N(\mu, 1)$ a 2 hodnoty (5 %) z $N(\mu, 10^2)$,
#'    teda s 10-krat vacsou smerodajnou odchylkou.
#'
#' **Jednovyberova uloha.** Testujeme
#'
#' $$H_0 \quad \mu = 0 \qquad H_1 \quad \mu \neq 0$$
#'
#' Pri Wilcoxonovom teste je namiesto $\mu$ median. Data generujeme tak, aby
#' mali strednu hodnotu 0.5, $H_0$ teda neplati a dobry test by ju mal
#' zamietnut. Z exponencialneho rozdelenia $Exp(1)$ (stredna hodnota 1)
#' odcitame 0.5.
#'
#' **Dvojvyberova uloha.** Testujeme
#'
#' $$H_0 \quad \mu_1 = \mu_2 \qquad H_1 \quad \mu_1 \neq \mu_2$$
#'
#' Prvy vyber je zo scenara so strednou hodnotou 0, druhy je ten isty typ
#' dat posunuty o 1. Oba vybery maju n hodnot zo zadania. Disperzie su
#' v oboch vyberoch rovnake, preto pouzijeme t-test s var.equal = T.
#'
#' **Sign-flipping permutacny test.** Ak plati $H_0$ a data su symetricke
#' okolo 0, kazda hodnota $x_i$ mohla rovnako pravdepodobne vyjst aj ako
#' $-x_i$. Nahodne zmenime znamienka vsetkych hodnot, vypocitame priemer
#' a zopakujeme to 10 000-krat. P-hodnota je podiel priemerov, ktore su
#' v absolutnej hodnote aspon taky velky ako priemer povodnych dat. Funkcia
#' na tento test v kniznici perm nie je, preto ho napiseme cez cyklus for.
sign_flip <- function(x) {
  priemery <- numeric(10000)
  for (j in 1:10000) {
    znamienka <- sample(c(-1, 1), length(x), replace = TRUE)
    priemery[j] <- mean(x * znamienka)
  }
  mean(abs(priemery) >= abs(mean(x)))
}
#' **Dvojvyberovy permutacny test** je permTS z kniznice perm. Hodnoty
#' oboch vyberov nahodne premiesa medzi skupiny a porovna rozdiel priemerov
#' s rozdielom v povodnych datach.
#'
#' Kazdy test vrati p-hodnotu. Aby sme nemuseli pre kazdy dataset pisat tri
#' testy znova, dame ich do dvoch funkcii. Vysledok je tabulka (data.frame)
#' so scenarom, nazvom testu a p-hodnotou.
p_jeden <- function(x, scenar) {
  data.frame(scenar = scenar,
             test = factor(c("t-test", "Wilcoxon", "permutacny"),
                           levels = c("t-test", "Wilcoxon", "permutacny")),
             p = c(t.test(x, mu = 0)$p.value,
                   wilcox.test(x, mu = 0)$p.value,
                   sign_flip(x)))
}
p_dva <- function(x, y, scenar) {
  data.frame(scenar = scenar,
             test = factor(c("t-test", "Mann-Whitney", "permutacny"),
                           levels = c("t-test", "Mann-Whitney", "permutacny")),
             p = c(t.test(x, y, var.equal = T)$p.value,
                   wilcox.test(x, y)$p.value,
                   permTS(x, y, method = "exact.mc",
                          control = permControl(nmc = 10000, setSEED = F))$p.value))
}
#' Kazdy scenar najprv ukazeme na jednom datasete. Potom generovanie
#' opakujeme R = 200-krat a pre kazdy test zistime, v kolkych percentach
#' opakovani zamietol $H_0$ (silu testu), a median p-hodnot.
set.seed(2026)
R <- 200

#'
#'# 2. Jednovyberova uloha - jeden dataset
x1 <- rnorm(10, 0.5, 1)
x2 <- rexp(12) - 0.5
x3 <- rexp(250) - 0.5
x4 <- c(rnorm(38, 0.5, 1), rnorm(2, 0.5, 10))

par(mfrow = c(2, 2))
hist(x1, main = "1. N(0.5, 1), n = 10", xlab = "x", ylab = "pocetnost")
hist(x2, main = "2. Exp(1) - 0.5, n = 12", xlab = "x", ylab = "pocetnost")
hist(x3, main = "3. Exp(1) - 0.5, n = 250", xlab = "x", ylab = "pocetnost")
hist(x4, main = "4. kontaminacia, n = 40", xlab = "x", ylab = "pocetnost")
par(mfrow = c(1, 1))

shapiro.test(x1)$p.value
shapiro.test(x2)$p.value
shapiro.test(x3)$p.value
shapiro.test(x4)$p.value
mean(x1)
mean(x2)
median(x2)
skewness(x2)
mean(x3)
median(x3)
skewness(x3)
mean(x4)
median(x4)
sd(x4)
sort(x4)[1:3]
#' Prvy dataset vyzera normalne (Shapiro-Wilk p = 0.32), hoci data maju
#' strednu hodnotu 0.5, vyberovy priemer vysiel -0.08. Pri n = 10 sa to
#' moze stat. Exponencialne data su sikme doprava (sikmost 1.47 a 1.42),
#' priemer je vacsi ako median (1.03 a 0.70 pri n = 12, 0.53 a 0.20 pri
#' n = 250). Normalitu Shapiro-Wilk test zamieta pri n = 12 (p = 0.013) aj
#' pri n = 250 (p = 1.3e-14). V kontaminovanych datach je jedna odlahla
#' hodnota -9.70, druha vysla len -2.41. Odlahla hodnota stiahla priemer na
#' 0.22, median 0.54 zostal blizko 0.5 a smerodajna odchylka je 1.91 namiesto
#' 1. Normalitu zamietame (p = 2.2e-08).

jeden <- rbind(p_jeden(x1, "1. N, n=10"),
               p_jeden(x2, "2. Exp, n=12"),
               p_jeden(x3, "3. Exp, n=250"),
               p_jeden(x4, "4. kont., n=40"))
tapply(jeden$p, list(jeden$scenar, jeden$test), round, 4)
#' P-hodnoty troch testov na tych istych datach:
#'
#' - Normalne data, n = 10: ziadny test $H_0$ nezamieta (p od 0.78 do
#'   0.92), lebo priemer vysiel blizko 0. Pri takom malom n nahodny vyber
#'   posun 0.5 nemusi ukazat.
#' - Exp, n = 12: vsetky testy zamietaju, t-test najtesnejsie (0.035),
#'   Wilcoxon (0.009) a permutacny test (0.011) maju mensie p-hodnoty.
#' - Exp, n = 250: vsetky p-hodnoty su prakticky 0. Pri sign-flip teste
#'   ziadny z 10 000 priemerov nebol taky velky ako priemer dat.
#' - Kontaminacia, n = 40: t-test (0.47) a permutacny test (0.55) $H_0$
#'   nezamietaju, Wilcoxon ano (0.015). Oba testy, ktore nezamietli,
#'   pracuju s priemerom, a ten odlahla hodnota -9.70 stiahla k nule.
#'   Wilcoxon pracuje s poradiami, pre neho je -9.70 len najmensia hodnota.
#'
#' Jeden dataset ale moze vyjst nahodou, preto generovanie opakujeme.

#'
#'# 3. Jednovyberova uloha - opakovanie
vys1 <- data.frame()
for (i in 1:R) {
  vys1 <- rbind(vys1,
                p_jeden(rnorm(10, 0.5, 1), "1. N, n=10"),
                p_jeden(rexp(12) - 0.5, "2. Exp, n=12"),
                p_jeden(rexp(250) - 0.5, "3. Exp, n=250"),
                p_jeden(c(rnorm(38, 0.5, 1), rnorm(2, 0.5, 10)), "4. kont., n=40"))
}
#' Podiel opakovani, v ktorych test zamietol $H_0$:
tapply(vys1$p < 0.05, list(vys1$scenar, vys1$test), mean)
#' Median p-hodnot:
tapply(vys1$p, list(vys1$scenar, vys1$test), median)


par(mfrow = c(2, 2))
boxplot(p ~ test, data = vys1[vys1$scenar == "1. N, n=10", ], ylim = c(0, 1),
        main = "1. N, n = 10", xlab = "test", ylab = "p-hodnota",
        cex.axis = 0.6)
abline(h = 0.05, col = "red")
boxplot(p ~ test, data = vys1[vys1$scenar == "2. Exp, n=12", ], ylim = c(0, 1),
        main = "2. Exp, n = 12", xlab = "test", ylab = "p-hodnota",
        cex.axis = 0.6)
abline(h = 0.05, col = "red")
boxplot(p ~ test, data = vys1[vys1$scenar == "3. Exp, n=250", ], ylim = c(0, 1),
        main = "3. Exp, n = 250", xlab = "test", ylab = "p-hodnota",
        cex.axis = 0.6)
abline(h = 0.05, col = "red")
boxplot(p ~ test, data = vys1[vys1$scenar == "4. kont., n=40", ], ylim = c(0, 1),
        main = "4. kontaminacia, n = 40", xlab = "test", ylab = "p-hodnota",
        cex.axis = 0.6)
abline(h = 0.05, col = "red")
par(mfrow = c(1, 1))
#' Podiel zamietnuti je sila testu, teda ako casto test odhali, ze $H_0$
#' neplati. Pri 200 opakovaniach su male rozdiely (napr. 0.310 a 0.325)
#' nahodne.
#'
#' - Normalne data, n = 10: t-test a Wilcoxon zamietli $H_0$ v 31 %
#'   opakovani, permutacny test v 32.5 %. Mediany p-hodnot su 0.11 az 0.13,
#'   vacsina boxov lezi nad cervenou ciarou. Posun 0.5 pri n = 10 vacsinou
#'   neodhali ziadny test. Wilcoxon ma median p-hodnot o nieco vacsi (0.131),
#'   lebo pouziva len poradia a cast informacie z dat strati.
#' - Exp, n = 12: najcastejsie zamietal permutacny test (28 %), potom
#'   t-test (24.5 %) a najmenej Wilcoxon (19.5 %, median p-hodnot 0.176).
#'   Wilcoxonov test testuje median, nie strednu hodnotu. Median
#'   $Exp(1) - 0.5$ je $\ln 2 - 0.5 = 0.19$, teda posun od 0 je pre neho
#'   mensi ako 0.5. Okrem toho Wilcoxon aj sign-flip test predpokladaju
#'   symetricke data, ktore tu nemame, preto ich p-hodnoty treba brat
#'   opatrne.
#' - Exp, n = 250: vsetky tri testy zamietli $H_0$ v 100 % opakovani,
#'   boxy lezia na nule. Pri velkom n ma priemer priblizne normalne
#'   rozdelenie, aj ked data normalne nie su, preto t-test funguje aj pri
#'   sikmych datach.
#' - Kontaminacia, n = 40: Wilcoxon zamietol v 77.5 % opakovani (median
#'   p-hodnot 0.007), t-test len v 45 % (median 0.067) a permutacny test
#'   v 52 % (median 0.040). Dve odlahle hodnoty zvacsia smerodajnu odchylku,
#'   t-statistika je preto mensia. Na poradia Wilcoxonovho testu nemaju
#'   odlahle hodnoty skoro ziadny vplyv.

#'
#'# 4. Dvojvyberova uloha - jeden dataset
a1 <- rnorm(10, 0, 1)
b1 <- rnorm(10, 1, 1)
a2 <- rexp(12)
b2 <- rexp(12) + 1
a3 <- rexp(250)
b3 <- rexp(250) + 1
a4 <- c(rnorm(38, 0, 1), rnorm(2, 0, 10))
b4 <- c(rnorm(38, 1, 1), rnorm(2, 1, 10))

par(mfrow = c(2, 2))
boxplot(a1, b1, names = c("vyber 1", "vyber 2"),
        main = "1. N, n = 10", xlab = "vyber", ylab = "x")
boxplot(a2, b2, names = c("vyber 1", "vyber 2"),
        main = "2. Exp, n = 12", xlab = "vyber", ylab = "x")
boxplot(a3, b3, names = c("vyber 1", "vyber 2"),
        main = "3. Exp, n = 250", xlab = "vyber", ylab = "x")
boxplot(a4, b4, names = c("vyber 1", "vyber 2"),
        main = "4. kontaminacia, n = 40", xlab = "vyber", ylab = "x")
par(mfrow = c(1, 1))
mean(b1) - mean(a1)
mean(b2) - mean(a2)
mean(b3) - mean(a3)
mean(b4) - mean(a4)
median(b4) - median(a4)
sd(a4)
sd(b4)
#' Rozdiel priemerov druheho a prveho vyberu je 1.73, 1.20 a 0.92
#' (skutocny posun je 1). Pri exponencialnych datach maju oba vybery dlhy
#' pravy chvost a v boxplotoch je vela odlahlych hodnot hore. V scenari
#' s kontaminaciou ma kazdy vyber jednu odlahlu hodnotu okolo -10 alebo 10.
#' Rozdiel priemerov je tam len 0.86, rozdiel medianov 1.27 a smerodajne
#' odchylky su 2.28 a 2.41 namiesto 1.

dva <- rbind(p_dva(a1, b1, "1. N, n=10"),
             p_dva(a2, b2, "2. Exp, n=12"),
             p_dva(a3, b3, "3. Exp, n=250"),
             p_dva(a4, b4, "4. kont., n=40"))
tapply(dva$p, list(dva$scenar, dva$test), round, 4)
#' - Normalne data, n = 10: vsetky testy zamietaju $H_0$, p-hodnoty su
#'   skoro rovnake (0.0019, 0.0021, 0.0026).
#' - Exp, n = 12: vsetky zamietaju, Mann-Whitney ma najmensiu p-hodnotu
#'   (0.0036), t-test najvacsiu (0.033).
#' - Exp, n = 250: vsetky zamietaju. Permutacny test ma p-hodnotu 0.0002,
#'   co je najmensia p-hodnota, ktoru vie pri 10 000 iteraciach dat.
#' - Kontaminacia, n = 40: t-test (0.104) a permutacny test (0.106) $H_0$
#'   nezamietaju, Mann-Whitney ano (p < 0.0001). Odlahle hodnoty zmensili
#'   rozdiel priemerov a zvacsili disperzie, poradia ovplyvnili malo.

#'
#'# 5. Dvojvyberova uloha - opakovanie
vys2 <- data.frame()
for (i in 1:R) {
  vys2 <- rbind(vys2,
                p_dva(rnorm(10, 0, 1), rnorm(10, 1, 1), "1. N, n=10"),
                p_dva(rexp(12), rexp(12) + 1, "2. Exp, n=12"),
                p_dva(rexp(250), rexp(250) + 1, "3. Exp, n=250"),
                p_dva(c(rnorm(38, 0, 1), rnorm(2, 0, 10)),
                      c(rnorm(38, 1, 1), rnorm(2, 1, 10)), "4. kont., n=40"))
}
#' Podiel opakovani, v ktorych test zamietol $H_0$:
tapply(vys2$p < 0.05, list(vys2$scenar, vys2$test), mean)
#' Median p-hodnot:
tapply(vys2$p, list(vys2$scenar, vys2$test), median)


par(mfrow = c(2, 2))
boxplot(p ~ test, data = vys2[vys2$scenar == "1. N, n=10", ], ylim = c(0, 1),
        main = "1. N, n = 10", xlab = "test", ylab = "p-hodnota",
        cex.axis = 0.6)
abline(h = 0.05, col = "red")
boxplot(p ~ test, data = vys2[vys2$scenar == "2. Exp, n=12", ], ylim = c(0, 1),
        main = "2. Exp, n = 12", xlab = "test", ylab = "p-hodnota",
        cex.axis = 0.6)
abline(h = 0.05, col = "red")
boxplot(p ~ test, data = vys2[vys2$scenar == "3. Exp, n=250", ], ylim = c(0, 1),
        main = "3. Exp, n = 250", xlab = "test", ylab = "p-hodnota",
        cex.axis = 0.6)
abline(h = 0.05, col = "red")
boxplot(p ~ test, data = vys2[vys2$scenar == "4. kont., n=40", ], ylim = c(0, 1),
        main = "4. kontaminacia, n = 40", xlab = "test", ylab = "p-hodnota",
        cex.axis = 0.6)
abline(h = 0.05, col = "red")
par(mfrow = c(1, 1))
#' - Normalne data, n = 10: t-test a permutacny test zamietli $H_0$
#'   v 58.5 % opakovani, Mann-Whitney v 54 %. Pri normalnych datach je
#'   t-test najlepsi a Mann-Whitney stratil len malo.
#' - Exp, n = 12: Mann-Whitney zamietol v 81.5 % opakovani (median
#'   p-hodnot 0.007), t-test v 64.5 % (0.020) a permutacny test v 65 %
#'   (0.016). Oba vybery maju rovnaky tvar a lisia sa len posunom, co je
#'   presne situacia, ked Mann-Whitney test porovnava zhodu rozdeleni.
#'   Velke hodnoty v pravom chvoste zvacsuju disperziu a t-test tym straca
#'   silu, poradia ovplyvnia malo.
#' - Exp, n = 250: vsetky testy zamietli v 100 % opakovani.
#' - Kontaminacia, n = 40: Mann-Whitney zamietol v 98.5 % opakovani,
#'   t-test len v 59.5 % a permutacny test v 60.5 %. Je to najvacsi rozdiel
#'   medzi testami v celom zadani. Dve odlahle hodnoty v kazdom vybere
#'   stacili na to, aby t-test v 40 % opakovani posun neodhalil.

#'
#'# 6. Zdovodnenie
#'
#' **Parametricke testy (t-test).** Pouzivaju priemer a smerodajnu
#' odchylku a predpokladaju normalne data. Pri normalnych datach su
#' najsilnejsie. Pri malom n a sikmych datach (n = 12) maju mensiu silu ako
#' Mann-Whitney. Pri n = 250 sikmost nevadi, priemer ma priblizne normalne
#' rozdelenie. Najviac im skodia odlahle hodnoty, lebo zvacsia smerodajnu
#' odchylku a posunu priemer.
#'
#' **Neparametricke testy (Wilcoxon, Mann-Whitney).** Pracuju s poradiami,
#' nie s hodnotami. Odlahla hodnota dostane len najmensie alebo najvacsie
#' poradie, preto boli najlepsie pri kontaminacii (77.5 % a 98.5 %)
#' a v dvojvyberovej ulohe aj pri sikmych datach (81.5 %). Pri normalnych
#' datach stratili oproti t-testu malo (54 % oproti 58.5 %). Jednovyberovy
#' Wilcoxon ale testuje median a predpoklada symetriu. Pri sikmych datach
#' je median (0.19) mensi ako stredna hodnota (0.5), preto mal pri n = 12
#' najmensiu silu (19.5 %).
#'
#' **Permutacne testy.** Nepotrebuju normalitu, rozdelenie statistiky
#' ziskaju z dat premiesanim (dvojvyberovy) alebo zmenou znamienok
#' (sign-flip). Statistika je ale ten isty priemer alebo rozdiel priemerov
#' ako pri t-teste. Preto mali vo vsetkych scenaroch takmer rovnake vysledky
#' ako t-test (napr. 58.5 % a 58.5 %, 64.5 % a 65 %) a odlahle hodnoty im
#' skodili rovnako. Pri kontaminacii mali o nieco viac zamietnuti (52 %
#' oproti 45 %), stale vsak ovela menej ako Wilcoxon. Vyhoda permutacnych
#' testov je, ze nepouzivaju t-rozdelenie, ktore pri malych sikmych
#' vzorkach neplati presne. Pri 10 000 iteraciach je najmensia p-hodnota
#' permTS 0.0002.
#'
#' **Velkost vzorky.** Pri n = 10 a 12 mali vsetky testy malu silu
#' (jednovyberove 20 az 32 %), jeden dataset mohol dat aj p = 0.78, hoci
#' $H_0$ neplatila. Pri n = 250 zamietli vsetky testy vzdy a na volbe testu
#' nezalezalo.

#'
#'# 7. Zaver
#'
#' - Pri normalnych datach davaju vsetky tri metody skoro rovnake vysledky,
#'   t-test a permutacny test su o nieco silnejsie ako Wilcoxon
#'   a Mann-Whitney.
#' - Pri sikmych datach a malom n (n = 12) bol v dvojvyberovej ulohe najlepsi
#'   Mann-Whitney (81.5 %, t-test 64.5 %). V jednovyberovej ulohe bol
#'   Wilcoxon najslabsi (19.5 %), lebo testuje median, ktory je mensi ako
#'   stredna hodnota, a symetria dat neplati.
#' - Pri n = 250 zamietli vsetky testy $H_0$ v 100 % opakovani, porusenie
#'   normality pri velkom n nevadi.
#' - Pri 5 % odlahlych hodnot boli neparametricke testy jasne najlepsie
#'   (77.5 % a 98.5 %), t-test a permutacny test stratili velku cast sily
#'   (45 az 60 %).
#' - Permutacne testy sa spravali takmer rovnako ako t-test, lebo pouzivaju
#'   ten isty priemer. Nepotrebuju normalitu, ale proti odlahlym hodnotam
#'   nepomahaju.
#' - Vysledky su z 200 opakovani, male rozdiely v podieloch (do 0.05) su
#'   nahodne.
