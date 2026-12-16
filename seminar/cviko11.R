#' ---
#' title: "Logisticka regresia"
#' author: "Jozef Barčák"
#' ---
#'
library(latexpdf)
#'# Logisticka regresia
#'
#' Patri k zovseobecnenym linearnym modelom. Modelujeme
#' $$p_i=P(Y_i=1)$$
#' Sledujeme dva znaky, Y-odchod klienta, X-cerpanie premiovych
#' sluzieb.
#'
churn <- readxl::read_xlsx("churn.xlsx")
str(churn)
t <- table(churn$odchod,churn$sluzba)
t
rownames(t) <- c("zostal","odisiel")
colnames(t) <- c("necerpa","cerpa")
t
#' prelozime logisticky model
logit1 <- glm(odchod~.,data=churn,family = binomial)
logit1
logit1$coefficients
#' Tvar logistickej regresie
#' $$y=\frac{1}{1+e^{1.386x}}$$
#'# Hodnotenie kvality modelu
#'
#' Pseudo koeficienty determinacie $R^2$
#' Skor porovname dva modely, nulovy a nas. Kniznica
#' DescTools
library(DescTools)
PseudoR2(logit1,which="all")
#' Cisla blizke nule, slaba vypovedna hodnota
library(pscl)
pR2(logit1)
#'# Hosmer-Lemeshow test
#'
#' (riadky 37-42 dopisane, na fotke neboli vidno)
library(ResourceSelection)
hl_test <- hoslem.test(churn$odchod,fitted(logit1),g=5)
hl_test
#' Tvar hypotezy $H_0\quad \{vhodny model\}$, kedze
#' p-hodnota <0.05, model nie je vhodny
#'
#'# Anova test
#'
#' Nulova hypoteza je, ze dva modely jednoduchsi a zlozitejsi
#' su ekvivalentne. Ak ano, vyberame jednoduchsi model.
anova(logit1)
#' Pre konstantny model je dev. 17.32 ak pridame vysvetlujucu
#' premennu sluzba klesne iba o jednu jednotku.
#' p hodnota>0.05, teda nezamietame hypotezu o
#' ekvivalencii modelov
#'# Waldov test
#'
#' V klasickom lin modeli je t-test pre parametre, tu je Waldov
#' test, interpretacia rovnaka.
summary(logit1)
#' p-hodnoty su>0.05, nezamietame hypotezy o nulovosti
#' parametra, aj Waldov test potvrdzuje nevhodnost modelu
#'
#'# Data kniznice mlbench
library(mlbench)
data(package="mlbench")
data("SynthDiabetes2")
str(SynthDiabetes2)
diab <- na.omit(SynthDiabetes2)
str(diab)
#' pomer chorych a zdravych
prop.table(table(diab$diabetes))*100
#' data su mierne nevyvazene, negat-1,pozit-2.
#' Ked budeme mat treningove a testovacie pomer ma
#' zostat zachovany
#'
#' Struktura dat
pairs(diab,col=diab$diabetes)
#' vhodnejsie su krabicove grafy v dvojiciach pre premennu
#' negat, pozit.
par(mfrow=c(2,4))
lapply(1:8,function(i)
  boxplot(diab[,i]~diab$diabetes,main=names(diab)[i]))
#' Korelacie
library(corrplot)
kk <- cor(diab[,1:8])
round(kk,2)
par(mfrow=c(1,1))
corrplot.mixed(kk,tl.pos="lt")
#' Vytvorime trenovacie a testovacie data
#'  nahodnym vyberom v pomere 70:30
library(caret)
set.seed(123)
train_index <- createDataPartition(diab$diabetes,p=0.7,
                                   list=F)
train_data <- diab[train_index,]
test_data <- diab[-train_index,]
nrow(train_data)
nrow(test_data)
#' pomery zachovane
prop.table(table(train_data$diabetes))
prop.table(table(test_data$diabetes))
model <- glm(diabetes~.,data=train_data,family=binomial)
summary(model)
#' Vylepsenie modelu procedurou step
model_step <- step(model,direction = "backward")
summary(model_step)
anova(model, model_step)
#' model step je vhodnejsi
anova(model_step)
#' test vyhodnotime pomocou p value
pchisq(322.42-217.7,df=3,lower.tail = F)
#' model_step je lepsi ako nulovy
PseudoR2(model_step,which="all")
PseudoR2(model,which="all")
#'# HL test
#' predikovane z modelu
pred_train <- fitted(model_step)
#' realne ale prevod na 0,1
y_numeric <- ifelse(train_data$diabetes=="pos",1,0)
hoslem.test(y_numeric,pred_train)
#' Tu konkretne p>0.18, dobra zhoda modelu a dat.
#'
#'# Chybova matica
probs_test <- predict(model_step,newdata=test_data,
                      type="response")
#' prevod na triedy ano, nie
preds_test <- ifelse(probs_test>0.5,"pos","neg")
preds_test <- factor(preds_test,
                     levels=levels(test_data$diabetes))
confusionMatrix(preds_test,test_data$diabetes,
                positive="pos")
#'# Interpretacia chybovej matice
#'
#' - Accuracy (0,8056): Model spravne klasifikoval 80,56 % vsetkych
#'   pripadov (87 zo 108). S 95 % spolahlivostou sa skutocna presnost
#'   pohybuje v intervale 71,83 % az 87,54 %.
#' - No Information Rate - NIR (0,6667): Ak by sme nepouzili ziadny model
#'   a vsetko tipovali ako najcastejsiu triedu (neg, ktora tvori 66,67 %
#'   dat), mali by sme uspesnost 66,67 %.
#' - P-Value [Acc > NIR] (0,001035): Kedze hodnota je vyrazne nizsia
#'   ako 0,05, presnost modelu (80,56 %) je statisticky vyznamne lepsia nez
#'   obycajne hadanie.
#' - Sensitivity / Citlivost (0,6944): Model dokaze spravne zachytit 69,44 %
#'   zo vsetkych realne pozitivnych pripadov (25 z 36). Zvysnych ~30,6 %
#'   prehliadne.
#' - Specificity / Specificita (0,8611): Model dokaze spravne vylucit
#'   86,11 % zo vsetkych realne negativnych pripadov (62 zo 72).
#' - Pos Pred Value / Precision (0,7143): Ak model oznaci pripad za
#'   pozitivny, s pravdepodobnostou 71,43 % ma naozaj pravdu (25 z 35).
#' - Neg Pred Value (0,8493): Ak model oznaci pripad za negativny, s
#'   pravdepodobnostou 84,93 % je skutocne negativny (62 zo 73).
#' - Prevalence (0,3333): Pozitivne pripady tvoria presne jednu tretinu
#'   (33,33 %) celej vzorky.
#' - Balanced Accuracy (0,7778): Priemer citlivosti a specificity (77,78 %),
#'   ktory lepsie odraza vykon pri nevyvazenych triedach.
#'
#'# ROC krivka, AUC, Youdenov index
library(pROC)
roc_obj <- roc(test_data$diabetes,probs_test,
               levels=c("neg","pos"))
auc_hodnota <- auc(roc_obj)
auc_hodnota
#' Najdenie cut pointu optimalne
naj_prah <- coords(roc_obj, "best",
                   ret = c("threshold", "sensitivity",
                           "specificity"))
naj_prah
#' Vykreslenie ROC krivky s vyznacenym optimalnym prahom a hodnotou AUC
plot(roc_obj,
     col = "#1f77b4",
     lwd = 2.5,
     main = paste0("ROC krivka (AUC = ", round(auc_hodnota, 3), ")"),
     xlab = "Specificita (1 - False Positive Rate)",
     ylab = "Senzitivita (True Positive Rate)")
points(naj_prah$specificity, naj_prah$sensitivity, pch = 19, col = "red", cex = 1.5)
text(naj_prah$specificity - 0.15, naj_prah$sensitivity - 0.05,
     labels = paste0("Prah = ", round(naj_prah$threshold, 3)), col = "red")
#' Nova matica zamen s optimalnym prahom
preds_opt <- ifelse(probs_test > naj_prah$threshold, "pos", "neg")
preds_opt <- factor(preds_opt, levels = levels(test_data$diabetes))
confusionMatrix(preds_opt, test_data$diabetes, positive = "pos")
