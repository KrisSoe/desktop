
###############
###Libraries###
###############
library(tidyverse)
library(medisr)
library(ggplot2)
library(GGally)
###############
###Load data###
###############

data_train <- tibble::tibble(medisr::eq5d_train)
?medisr::eq5d          # variabelnavne, enheder, kodning
glimpse(data_train)
summary(data_train)

###################
###Data cleaning###
###################


data_train <- data_train %>%
  mutate(
    #sex: 0 = Female, 1 = Male
    sex=ifelse(sex==1, yes = "Male", no = "Female")
  )

#################
###Modellering###
#################

model1 <- lm(eq5d ~ AL + EC + IC + age + sex, data = data_train) #"forudsig eq5d ud fra AL, EC, IC, age og sex". R udregner, hvor meget hver variabel bidrager (koefficienterne).
summary(model1)

model2 <- lm(eq5d ~ (AL + EC + IC + age) * sex, data = data_train) #alle variabler afhænger af køn i denne model
summary(model2)

model3 <- lm(eq5d ~ AL + EC + IC + age * sex, data = data_train) #der er forskel på eq5d outcome afhængig af alder og køn
summary(model3)

anova (model1, model2,model3) #ved ikke helt hvorfor dette gøres eller hvad det fortæller

#####################
###Krydsvalidering###
#####################

set.seed(1)
k <- 5
fold <- sample(rep(1:k, length.out = nrow(data_train)))

cv_rmse <- function(formel) {
  fejl <- numeric(k)
  for (i in 1:k) {
    traen <- data_train[fold != i, ]
    test  <- data_train[fold == i, ]
    m <- lm(formel, data = traen)
    pred <- predict(m, newdata = test)
    fejl[i] <- sqrt(mean((test$eq5d - pred)^2))
  }
  mean(fejl)
}

cv_rmse(eq5d ~ AL + EC + IC + age + sex)
cv_rmse(eq5d ~ (AL + EC + IC + age) * sex)
cv_rmse(eq5d ~ AL + EC + IC + age * sex)

#rmse for hver model er næsten identiske, hvor model 2 er lavest. Man vil gå med den simpleste model, og fordi forskellen er så lille vælges model1.
#RMSE: Hvor store modellens fejl er, hvor store fejl vægtes ekstra. Det er et mål for, hvor langt modellens forudsigelser typisk ligger fra de observerede værdier.

#model 1 vælges til validering og prædiktion på test data
#1) Forudsig på testdata med model1

###############
###Load data###
###############

data_test <- medisr::eq5d_test

###################
###Data cleaning###
###################

data_test <- data_test %>%
  mutate(
    #sex: 0 = Female, 1 = Male
    sex=ifelse(sex==1, yes = "Male", no = "Female")
  )

#####################################
###Prædiktionsmodellen praktiseres###
#####################################

pred_test <- predict(model1, newdata = data_test)

head(pred_test)
length(pred_test)
nrow(data_test)

#length(pred_test) og nrow(data_test) er begge 301, så du har én forudsigelse for hver af de 301 patienter i testdata.

#2) Beregn RMSE, MAE og R² på testdata

obs <- data_test$eq5d
res <- obs - pred_test

rmse <- sqrt(mean(res^2))
mae  <- mean(abs(res))
r2   <- 1 - sum(res^2) / sum((obs - mean(obs))^2)

c(RMSE = rmse, MAE = mae, R2 = r2)

#3) Lav Bland-Altman-plottet

mean_val <- (obs + pred_test) / 2      # x-axis: mean of observed and predicted
diff     <- obs - pred_test            # y-axis: difference (same as residuals)

bias  <- mean(diff)
sd_d  <- sd(diff)
lower <- bias - 1.96 * sd_d
upper <- bias + 1.96 * sd_d

plot(mean_val, diff,
     xlab = "Mean of observed and predicted EQ-5D",
     ylab = "Observed - predicted EQ-5D",
     main = "Bland-Altman plot, test data")
abline(h = bias, col = "blue", lwd = 2)
abline(h = c(lower, upper), col = "red", lty = 2)
legend("topleft",
       legend = c("Bias", "Limits of agreement (±1.96 SD)"),
       col = c("blue", "red"), lty = c(1, 2), lwd = c(2, 1), bty = "n")

c(Bias = bias, Lower = lower, Upper = upper)

##################################
###ICC, test-retest reliability###
##################################

sqrt(0.5005) #sqrt af den beregnede r^2
cor(pred_test, obs) #kontrol

#MAE: Hvor stor den gennemsnitlige absolutte fejl er.
#R²: Hvor stærkt de faktiske og forudsagte værdier hænger lineært sammen.
