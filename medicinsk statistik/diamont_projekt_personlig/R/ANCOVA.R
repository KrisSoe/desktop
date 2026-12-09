###########
##Library##
###########
library(emmeans)
library(tidyverse)

#############
##Load Data##
#############
HbA1c_final <- readRDS("./GeneratedData/HbA1c_final.rds")
View(HbA1c_final)

##########################
## Klargøring til ANCOVA##
##########################
#Opretter ANCOVA-datasæt med stamdata
ancova_data <- HbA1c_final %>%
  select(
    id_Patient,
    RandomiseringGruppeTekst,
    AfslutningMaadeTekst,
    Koen,
    HbA1cBaseline,
    HbA1cFollowUp
  )

#Undersøger datatyper og kategorier
str(ancova_data)
table(ancova_data$RandomiseringGruppeTekst, useNA = "ifany")
table(ancova_data$AfslutningMaadeTekst, useNA = "ifany")
table(ancova_data$Koen, useNA = "ifany")

colSums(is.na(ancova_data))

################################
##Opretter nyt komplet dataset##
################################
#Ekskluderer patienter afsluttet før tid samt patienter med manglende værdier
############################
## Create complete dataset
############################

ancova_complete <- ancova_data %>%
  filter(
    AfslutningMaadeTekst == "Fuldført som planlagt",
    !is.na(HbA1cBaseline),
    !is.na(HbA1cFollowUp),
    !is.na(RandomiseringGruppeTekst),
    !is.na(Koen)
  ) %>%
  mutate(
    RandomiseringGruppeTekst = factor(RandomiseringGruppeTekst),
    Koen = factor(Koen)
  ) %>%
  droplevels()

View(ancova_complete)

#Kontrollerer antal:
table(ancova_complete$RandomiseringGruppeTekst)
#Intervention      Kontrol
#   163          156

table(
  ancova_complete$AfslutningMaadeTekst,
  ancova_complete$RandomiseringGruppeTekst
)
#                        Intervention Kontrol
#Fuldført som planlagt          163     156


table(
  ancova_complete$Koen,
  ancova_complete$RandomiseringGruppeTekst
)
#  Intervention Kontrol
#Kvinde           62      40
#Mand            101     116

nrow(ancova_complete)
#Patienter i alt efter ekslusion = 319



##################
##ANCOVA Analyse##
##################
#Sætter kontrolgruppen som referencegruppe

ancova_complete$RandomiseringGruppeTekst <- relevel(
  ancova_complete$RandomiseringGruppeTekst,
  ref = "Kontrol"
)

ancova_model <- lm(
  HbA1cFollowUp ~ HbA1cBaseline +
    RandomiseringGruppeTekst +
    Koen,
  data = ancova_complete
)

summary(ancova_model)

Call:
  lm(formula = HbA1cFollowUp ~ HbA1cBaseline + RandomiseringGruppeTekst +
       Koen, data = ancova_complete)

Residuals:
  Min      1Q  Median      3Q     Max
-31.329  -4.218   0.060   4.171  38.466

Coefficients:
  Estimate Std. Error t value Pr(>|t|)
(Intercept)                          24.03135    2.17890  11.029   <2e-16 ***
  HbA1cBaseline                         0.56486    0.03042  18.569   <2e-16 ***
  RandomiseringGruppeTekstIntervention -7.73929    0.86191  -8.979   <2e-16 ***
  KoenMand                              0.27640    0.91742   0.301    0.763
---
  Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

Residual standard error: 7.572 on 315 degrees of freedom
Multiple R-squared:  0.6024,	Adjusted R-squared:  0.5986
F-statistic: 159.1 on 3 and 315 DF,  p-value: < 2.2e-16

######################
##Test Interaktionen##
######################

ancova_interaction <- lm(
  HbA1cFollowUp ~ HbA1cBaseline * RandomiseringGruppeTekst +
    Koen,
  data = ancova_complete
)

anova(ancova_model, ancova_interaction)

summary(ancova_interaction)

Call:
  lm(formula = HbA1cFollowUp ~ HbA1cBaseline * RandomiseringGruppeTekst +
       Koen, data = ancova_complete)

Residuals:
  Min      1Q  Median      3Q     Max
-31.064  -4.104  -0.115   4.066  39.149

Coefficients:
  Estimate Std. Error t value Pr(>|t|)
(Intercept)                                        19.78462    2.76041   7.167  5.5e-12 ***
  HbA1cBaseline                                       0.63085    0.04028  15.661  < 2e-16 ***
  RandomiseringGruppeTekstIntervention                1.82749    3.96137   0.461   0.6449
KoenMand                                            0.16689    0.91114   0.183   0.8548
HbA1cBaseline:RandomiseringGruppeTekstIntervention -0.15057    0.06088  -2.473   0.0139 *
  ---
  Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

Residual standard error: 7.511 on 314 degrees of freedom
Multiple R-squared:   0.61,	Adjusted R-squared:  0.6051
F-statistic: 122.8 on 4 and 314 DF,  p-value: < 2.2e-16

confint(ancova_interaction)

2.5 %      97.5 %
  (Intercept)                                        14.3533774 25.21585868
HbA1cBaseline                                       0.5515972  0.71010564
RandomiseringGruppeTekstIntervention               -5.9666851  9.62167121
KoenMand                                           -1.6258227  1.95959606
HbA1cBaseline:RandomiseringGruppeTekstIntervention -0.2703567 -0.03079078

#########
##Plots##
#########
par(mfrow = c(2, 2))
plot(ancova_interaction)
par(mfrow = c(1, 1))


###########################################
#Beregning af de justerede gruppeforskelle#
###########################################
emmeans(
  ancova_interaction,
  pairwise ~ RandomiseringGruppeTekst,
  at = list(HbA1cBaseline = c(50, 60, 70))
)

$emmeans
RandomiseringGruppeTekst emmean    SE  df lower.CL upper.CL
Kontrol                    57.7 0.676 314     56.4     59.0
Intervention               50.5 0.606 314     49.3     51.7

Results are averaged over the levels of: HbA1cBaseline, Koen
Confidence level used: 0.95

$contrasts
contrast               estimate    SE  df t.ratio p.value
Kontrol - Intervention     7.21 0.882 314   8.174 <0.0001

Results are averaged over the levels of: HbA1cBaseline, Koen





