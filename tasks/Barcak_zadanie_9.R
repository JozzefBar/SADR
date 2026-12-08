#' ---
#' title: "Zadanie 9: Predikcia odchodu zakaznikov pomocou logistickej regresie"
#' author: "Jozef Barčák"
#' output: html_document
#' ---
#'
#' Cielom je urcit model binarnej logistickej regresie, ktory predikuje
#' odchod zakaznika telekomunikacneho operatora (premenna Churn), vysvetlit
#' hlavne faktory odchodu a navrhnut odporucanie pre prax. Testy robime na
#' hladine vyznamnosti $\alpha = 0.05$.

#+ message = FALSE
library(DescTools)
library(ResourceSelection)
library(caret)
library(pROC)
library(corrplot)

#'
#'# 1. Data
#'
#' Data Telco Customer Churn nacitame priamo z GitHubu.
url <- "https://raw.githubusercontent.com/IBM/telco-customer-churn-on-icp4d/master/data/Telco-Customer-Churn.csv"
df <- read.csv(url, stringsAsFactors = TRUE)
str(df)
summary(df)
#' Mame 7043 zakaznikov a 21 premennych. customerID je len oznacenie
#' zakaznika, do modelu ho nedame. tenure je pocet mesiacov, kolko je
#' zakaznik u operatora, MonthlyCharges mesacna a TotalCharges celkova
#' platba. Ostatne premenne su faktory (sluzby, typ zmluvy, sposob platby).
sum(is.na(df))
df[is.na(df$TotalCharges), c("tenure", "MonthlyCharges", "TotalCharges")]
#' 11 hodnot TotalCharges chyba. Su to zakaznici s tenure = 0, ktori este
#' nezaplatili ziadnu celkovu platbu. Tychto 11 riadkov vynechame.
df$customerID <- NULL
df <- na.omit(df)
dim(df)

#'
#'# 2. Prieskumna analyza
table(df$Churn)
prop.table(table(df$Churn)) * 100
#' Odislo 1869 zakaznikov (26.6 %), zostalo 5163 (73.4 %). Data su mierne
#' nevyvazene.
par(mfrow = c(1, 2))
boxplot(tenure ~ Churn, data = df, col = c("lightblue", "salmon"),
        main = "Doba u operatora podla odchodu", xlab = "odchod",
        ylab = "tenure (mesiace)")
boxplot(MonthlyCharges ~ Churn, data = df, col = c("lightblue", "salmon"),
        main = "Mesacna platba podla odchodu", xlab = "odchod",
        ylab = "MonthlyCharges")
par(mfrow = c(1, 1))
tapply(df$tenure, df$Churn, median)
tapply(df$MonthlyCharges, df$Churn, median)
#' Zakaznici, ktori odisli, boli u operatora kratsie (median 10 mesiacov
#' oproti 38) a platili viac (median 79.65 oproti 64.45).
#'
#' Podiel odchodov podla typu zmluvy, internetu a sposobu platby (v kazdom
#' riadku je spolu 100 %):
round(prop.table(table(df$Contract, df$Churn), 1) * 100, 1)
round(prop.table(table(df$InternetService, df$Churn), 1) * 100, 1)
round(prop.table(table(df$PaymentMethod, df$Churn), 1) * 100, 1)
#' Pri mesacnej zmluve odislo 42.7 % zakaznikov, pri rocnej 11.3 % a pri
#' dvojrocnej len 2.8 %. Pri opticnom internete odislo 41.9 %, pri DSL
#' 19.0 % a bez internetu 7.4 %. Pri platbe elektronickym sekom odislo
#' 45.3 %, pri ostatnych sposoboch 15.3 az 19.2 %.
#'
#' Korelacie ciselnych premennych
kk <- cor(df[, c("tenure", "MonthlyCharges", "TotalCharges")])
round(kk, 2)
corrplot.mixed(kk)
#' TotalCharges silno koreluje s tenure (0.83) a s MonthlyCharges (0.65).
#' Celkova platba je priblizne tenure krat mesacna platba, nenesie teda
#' novu informaciu.

#'
#'# 3. Trenovacie a testovacie data
#'
#' Data rozdelime nahodne v pomere 70:30, seed je moje ID 128090.
set.seed(128090)
train_index <- createDataPartition(df$Churn, p = 0.7, list = F)
train_data <- df[train_index, ]
test_data <- df[-train_index, ]
nrow(train_data)
nrow(test_data)
prop.table(table(train_data$Churn))
prop.table(table(test_data$Churn))
#' V trenovacich datach je 4924 a v testovacich 2108 zakaznikov. Podiel
#' odchodov (26.6 %) je v oboch rovnaky.

#'
#'# 4. Model so vsetkymi premennymi
model <- glm(Churn ~ ., data = train_data, family = binomial)
summary(model)
#' 7 koeficientov je NA. Uroven "No internet service" pri OnlineSecurity,
#' OnlineBackup, DeviceProtection, TechSupport, StreamingTV
#' a StreamingMovies maju presne tie iste zakaznici ako InternetService
#' "No":
table(train_data$InternetService, train_data$StreamingTV)
#' Podobne "No phone service" pri MultipleLines je to iste ako
#' PhoneService "No". Tieto urovne nenesu novu informaciu, preto ich model
#' nevie odhadnut. Vacsina premennych je podla Waldovho testu nevyznamna
#' (p > 0.05).

#'
#'# 5. Vyber premennych procedurou step
model_step <- step(model, direction = "backward")
summary(model_step)
anova(model, model_step)
pchisq(2.8414, df = 5, lower.tail = F)
#' $H_0$: modely su rovnocenne. p-hodnota 0.724 > 0.05, nezamietame $H_0$,
#' vyberame jednoduchsi model_step. Step vynechal gender, Partner,
#' PhoneService, OnlineSecurity, OnlineBackup a TechSupport. AIC kleslo
#' z 4151.4 na 4144.3.
#'
#' V model_step je vsak MonthlyCharges zaporny (-0.062), hoci zakaznici
#' s vyssou platbou odchadzaju castejsie (graf v casti 2). Mesacna platba
#' je cena sluzieb, ktore uz su v modeli (internet, streaming, ...), preto
#' sa ich vplyvy navzajom kompenzuju a koeficienty sa tazko vysvetluju.
PseudoR2(model_step, which = "all")
y_numeric <- ifelse(train_data$Churn == "Yes", 1, 0)
hoslem.test(y_numeric, fitted(model_step))
#' Hosmer-Lemeshow test: $H_0$: model je vhodny. p-hodnota 0.0005 < 0.05,
#' zamietame $H_0$, model_step nema dobru zhodu s datami.

#'
#'# 6. Model bez platieb
#'
#' Z modelu vynechame MonthlyCharges (cena sluzieb, ktore uz su v modeli)
#' a TotalCharges (priblizne tenure krat MonthlyCharges). Potom znova
#' pouzijeme step.
model2 <- glm(Churn ~ . - MonthlyCharges - TotalCharges, data = train_data,
              family = binomial)
model2_step <- step(model2, direction = "backward")
summary(model2_step)
#' Step vynechal gender, Partner, PhoneService a DeviceProtection.
#' 5 koeficientov je opat NA, z rovnakeho dovodu ako v casti 4.
AIC(model_step, model2_step)
PseudoR2(model2_step, which = "all")
hoslem.test(y_numeric, fitted(model2_step))
#' - AIC je 4155.2, o 10.9 vyssie ako pri model_step (4144.3), rozdiel je
#'   maly.
#' - McFadden $R^2$ je 0.278 (model_step 0.280), Nagelkerke 0.401
#'   (model_step 0.404). Model vysvetluje odchod stredne dobre.
#' - Hosmer-Lemeshow test: p-hodnota 0.168 > 0.05, nezamietame $H_0$,
#'   model2_step ma dobru zhodu s datami.
#'
#' model2_step je skoro rovnako dobry, prejde Hosmer-Lemeshow testom
#' a jeho koeficienty sa daju vysvetlit. Vyberame ho ako vysledny model.
anova(model2_step)
#' Premenne pridavame postupne a sledujeme, o kolko klesne deviancia.
#' Najviac ju znizi tenure (o 671.3), InternetService (o 422.8)
#' a MultipleLines (o 133.3). Okrem OnlineBackup (p-hodnota 0.078) je pre
#' vsetky premenne p-hodnota < 0.05.
#' Model ako celok porovname s nulovym modelom (len konstanta):
pchisq(5702.8 - 4117.2, df = 18, lower.tail = F)
#' p-hodnota je skoro 0, zamietame $H_0$, model je lepsi ako nulovy.

#'
#'# 7. Presnost na testovacich datach
probs_test <- predict(model2_step, newdata = test_data, type = "response")
preds_test <- ifelse(probs_test > 0.5, "Yes", "No")
preds_test <- factor(preds_test, levels = levels(test_data$Churn))
confusionMatrix(preds_test, test_data$Churn, positive = "Yes")
#' Pri hranici 0.5 je presnost 79.7 %, co je viac ako 73.4 %, ktore by sme
#' dosiahli, keby sme kazdemu predpovedali "No" (p-hodnota 1.3e-11).
#' Specificita je 0.899, zostavajucich zakaznikov model rozpozna dobre.
#' Senzitivita je len 0.516, model rozpozna len 52 % zakaznikov, ktori
#' naozaj odisli.
#'
#' ROC krivka, AUC a Youdenov index
roc_obj <- roc(test_data$Churn, probs_test, levels = c("No", "Yes"))
auc(roc_obj)
plot(roc_obj, main = "ROC krivka modelu na testovacich datach",
     xlab = "specificita", ylab = "senzitivita")
coords(roc_obj, "best", best.method = "youden")
#' AUC je 0.849, model dobre odlisuje zakaznikov, ktori odidu, od tych,
#' ktori zostanu. Optimalna hranica podla Youdenovho indexu je 0.25.
preds_youden <- ifelse(probs_test > 0.25, "Yes", "No")
preds_youden <- factor(preds_youden, levels = levels(test_data$Churn))
confusionMatrix(preds_youden, test_data$Churn, positive = "Yes")
#' S hranicou 0.25 stupne senzitivita z 0.516 na 0.798, model zachyti
#' 80 % odchadzajucich zakaznikov. Specificita klesne na 0.749 a presnost
#' na 76.2 %. Pre operatora je dolezitejsie zachytit odchadzajucich
#' zakaznikov, preto je nizsia hranica vhodnejsia.

#'
#'# 8. Interpretacia faktorov
#'
#' Kladny koeficient znamena vyssiu pravdepodobnost odchodu, zaporny nizsiu.
#' Ked koeficient umocnime ($e^{b}$), dostaneme pomer sanci (odds ratio),
#' kolkokrat sa zmenia sance na odchod.
round(exp(coef(model2_step)), 3)
#' Faktory, ktore zvysuju odchod:
#'
#' - Opticny internet: sance na odchod su 2.37-krat vyssie ako pri DSL.
#' - Platba elektronickym sekom: 1.35-krat vyssie ako pri bankovom prevode.
#' - Elektronicka faktura (PaperlessBilling): 1.35-krat vyssie.
#' - Streaming filmov (1.39-krat) a TV (1.29-krat), viac liniek (1.41-krat).
#'
#' Faktory, ktore znizuju odchod:
#'
#' - Typ zmluvy: rocna zmluva ma sance na odchod 0.50-krat a dvojrocna
#'   0.32-krat oproti mesacnej, teda o 50 % a 68 % nizsie.
#' - tenure: kazdy dalsi mesiac znizi sance na odchod 0.964-krat (o 3.6 %),
#'   za rok to je $0.964^{12} = 0.64$, teda o 36 %.
#' - Technicka podpora (0.69-krat) a online zabezpecenie (0.74-krat).
#' - Bez internetu: 0.45-krat oproti DSL.
#'
#' SeniorCitizen, Dependents a OnlineBackup su v modeli, ale ich p-hodnota
#' je nad 0.05 (0.094, 0.108, 0.085), ich vplyv nie je preukazany.

#'
#'# 9. Odporucanie pre prax
#'
#' - Prevadzat zakaznikov z mesacnej zmluvy na rocnu alebo dvojrocnu, napr.
#'   zlavou za dlhsiu zmluvu. Je to najsilnejsi ochranny faktor.
#' - Starat sa o novych zakaznikov v prvych mesiacoch, riziko odchodu je
#'   vtedy najvyssie.
#' - Preverit spokojnost s opticnym internetom (cena, kvalita), tam
#'   odchadza 41.9 % zakaznikov.
#' - Ponukat technicku podporu a online zabezpecenie, zakaznici s nimi
#'   odchadzaju menej.
#' - Motivovat k automatickej platbe namiesto elektronickeho seku.
#' - Model s hranicou 0.25 pouzit na vyber rizikovych zakaznikov, ktorym
#'   operator ponukne vyhodnejsiu zmluvu.

#'
#'# 10. Zaver
#'
#' - Z 7032 zakaznikov odislo 26.6 %. Model sme trenovali na 70 % dat
#'   a testovali na 30 %.
#' - Vysledny model (step bez MonthlyCharges a TotalCharges) ma AIC 4155.2,
#'   McFadden $R^2$ 0.278 a prejde Hosmer-Lemeshow testom (p = 0.168).
#'   Model so vsetkymi premennymi po step ma o nieco nizsie AIC (4144.3),
#'   ale Hosmer-Lemeshow test ho zamieta (p = 0.0005).
#' - Na testovacich datach je AUC 0.849. Pri hranici 0.25 (Youden) model
#'   zachyti 79.8 % odchadzajucich zakaznikov.
#' - Najviac odchod zvysuje opticny internet, platba elektronickym sekom
#'   a mesacna zmluva. Najviac ho znizuje dlhsia zmluva, dlhsia doba
#'   u operatora, technicka podpora a online zabezpecenie.
