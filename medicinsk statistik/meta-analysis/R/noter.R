

library(stats)
library(meta)
library(medisr)
library(dplyr)
library(tidyverse)

###dpqr###

###Densitetsfunktionen###
newdnorm <- function(x, mean, sd) {
  (1/sqrt(2*pi*sd^2))*exp(-(x-mean)^2)/(2*sd^2)
}

newdnorm <- function(x, mean, sd) {
  (1 / sqrt(2 * pi * sd^2)) *
    exp(-((x - mean)^2) / (2 * sd^2))
}

1+3

dataset01 <- medisr::dataset01
View(dataset01)

?metacont

model <- metacont(
)

#Opgave
#Use the metacont() funtion to make a meta-analysis save as model
model <- dataset01 |>
  mutate(subgroup = if_else(parse_number(year) >= 1990, "90s","80s")) |>
  metacont(Ne,Me,Se,Nc,Mc,Sc,studlab = paste(author,year),data = _, subgroup = subgroup) |>
  forest(layout = "meta8")


#Use the class() on the model, what does this mean?

class(model)

#Use summary() on the model

summary(model)

Length Class      Mode
xlim                   2     -none-     numeric
addrows.below.overall  1     -none-     numeric
colgap                 1     simpleUnit numeric
colgap.left            1     simpleUnit numeric
colgap.right           1     simpleUnit numeric
colgap.studlab         1     simpleUnit numeric
colgap.forest          1     simpleUnit numeric
colgap.forest.left     1     unit       list
colgap.forest.right    1     unit       list
main                   1     -none-     character
gap.main               1     -none-     numeric
just.main              1     -none-     character
xpos.main              1     -none-     numeric
fs.main                1     -none-     numeric
ff.main                1     -none-     character
col.main               1     -none-     character
lineheight.main        1     -none-     numeric
studlab               17     -none-     character
TE.format             32     -none-     character
seTE.format           32     -none-     character
cluster.format        15     -none-     character
cycles.format         15     -none-     character
effect.format         32     -none-     character
ci.format             32     -none-     character
effect.ci.format      32     -none-     character
leftcols               7     -none-     character
rightcols              4     -none-     character
leftlabs               7     -none-     character
leftjust               7     -none-     character
rightlabs              4     -none-     character
rightjust              4     -none-     character
autosize               1     -none-     character

#Make a forrest plot and a funnel plot


#Når man gemmer noget inde i en parentes både defineres og printes objektet så man sparer en linje eks.:
(mu <- 13.54-20.77)

#> (mu <- 13.54-20.77)
#[1] -7.23

#Opgave

direct <- medisr::direct
?direct

#Calculate logRR and RD (compare with already calculated in data)
(direct$RD_calc <-
  direct$Responders15/direct$No_randomised15 -
  direct$Responders16/direct$No_randomised16)

[1]  0.17419679  0.07637787  0.29169792  0.02358491  0.19047619
[6]  0.16029963  0.08743381  0.16867089  0.14346538          NA
[11]          NA  0.16819421  0.09778300 -0.01600000  0.09309591
[16]  0.17052731  0.10768761
attr(,"label")
[1] "15 Responders"
attr(,"format.stata")
[1] "%10.0g"

(direct$logRR_calc <-
  log(
    (direct$Responders15/direct$No_randomised15) /
        (direct$Responders16/direct$No_randomised16)
  )
)

[1]  0.38800945  0.15365761  0.50781486  0.09909090  0.84729786
[6]  0.47070563  0.25325191  0.28752581  0.31775148          NA
[11]          NA  0.30476495  0.19535577 -0.03448618  0.16612068
[16]  0.35929743  0.20118709
attr(,"label")
[1] "15 Responders"
attr(,"format.stata")
[1] "%10.0g"

head(direct[, c("RD", "RD_calc", "logRR", "logRR_calc")])

# A tibble: 6 × 4
RD RD_calc  logRR logRR_calc
<dbl>   <dbl>  <dbl>      <dbl>
1 0.174   0.174  0.388      0.388
2 0.0764  0.0764 0.154      0.154
3 0.292   0.292  0.508      0.508
4 0.0236  0.0236 0.0991     0.0991
5 0.190   0.190  0.847      0.847
6 0.160   0.160  0.471      0.471

#De kalkulerede værdier stemmer overens med de opgivne værdier.

#Calculate se_logRR and se_RD (compare with already calculated in data, formula for se_RD is not available in the online version of the book but can be found using google. In book see 3.1.2 and 3.1.3)

(direct$se_logRR_calc <- sqrt(
  1/direct$Responders15 -
    1/direct$No_randomised15 +
    1/direct$Responders16 -
    1/direct$No_randomised16)
)

[1] 0.1241208 0.1218232 0.1337261 0.3073523 0.6172134 0.2136244 0.2090899
[8] 0.1355002 0.1306583        NA        NA 0.1018477 0.1192549 0.1359890
[15] 0.1270697 0.1134867 0.1080416
attr(,"label")
[1] "15 Responders"
attr(,"format.stata")
[1] "%10.0g"

p1 <- direct$Responders15/direct$No_randomised15
p0 <- direct$Responders16/direct$No_randomised16

(direct$se_RD_calc <- sqrt(
  p1*(1-p1)/direct$No_randomised15 +
    p0*(1-p0)/direct$No_randomised16)
)

[1] 0.05364678 0.06012599 0.07020446 0.07197042 0.12811290 0.07015623
[7] 0.07149183 0.07685205 0.05747800         NA         NA 0.05433603
[13] 0.05887106 0.06307329 0.07056525 0.05211112 0.05697082
attr(,"label")
[1] "15 Responders"
attr(,"format.stata")
[1] "%10.0g"

head(
  direct[, c(
    "se_RD", "se_RD_calc",
    "se_logRR", "se_logRR_calc"
  )]
)

# A tibble: 6 × 4
se_RD se_RD_calc se_logRR se_logRR_calc
<dbl>      <dbl>    <dbl>         <dbl>
  1 0.0536     0.0536    0.124         0.124
2 0.0601     0.0601    0.122         0.122
3 0.0702     0.0702    0.134         0.134
4 0.0720     0.0720    0.307         0.307
5 0.128      0.128     0.617         0.617
6 0.0702     0.0702    0.214         0.214

#Use metagen to make a meta-analysis based on logRR and se_logRR and make the forestplot.
?metagen

meta_logRR_se <- metagen(TE=logRR,seTE=se_logRR, sm="RR", data=direct) #TE bruges fordi logRR er effektmålet, og se_logRR er standardfejlen til effektmålet. Vi kan bruge log og se værdierne direkte med metagen, fordi de allerede er kalkuleret.

forest(meta_logRR_se)

#Underviseren brugte metabin(). Resultaterne fra metagen() og metabin() bør være næsten identiske, fordi metagen() bruger de allerede beregnede logRR og standardfejl, mens metabin() selv beregner dem ud fra rådataene.

#Interpret I2, tau2 and CohranesQ, what is more fitting, random of fixed effects model?
Der er ikke så stor forskel, fordi studierne er meget homogene. Kan man både visuelt se på forestplottet
samt på cohranesQ herunder:

Test of heterogeneity:
  Q d.f. p-value
14.40   14  0.4200 #p-værdi ikke signifikant for at der er heterogenitet

I^2
I^2 = 2.8% [0.0%; 54.9%] #I^2 er meget lav, bekræfter homogenitet

og tau^2
tau^2 = 0.0006 #meget lav, bekræfter homogenitet

#Use metabin to make a fixed effects meta-analysis based on responders and nonresponders, report estimates for RR, OR and RD, which do you prefer?
