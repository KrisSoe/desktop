
#####################
### Data cleaning ###
#####################

###############
### Library ###
###############
library(readr)
library(tidyverse)
library(tableone)

#################
### Load data ###
#################

mabp_data<- medisr::mabp
mabp_data <- tibble::tibble(mabp_data)
#View(mabp_data)
sum(is.na(mabp_data))
colSums(is.na(mabp_data))
#Omkonvertering af kategoriske variabler

#Sex, diabetes, hypertoni og NIHSS
mabp_data_chr <- mabp_data %>%
  mutate(
    sex_chr=ifelse(sex==1,yes="Female", no="Male"),
    diabates_chr=ifelse(Diabetes==1,yes="Yes",no="No"),
    hypertension_chr=ifelse(Hyperton==1,yes="Yes",no="No"),
    nihss_chr=case_when(
      nihss_adm ==0 ~ "No stroke",
      nihss_adm >= 1 & nihss_adm <= 4 ~"Minor stroke",
      nihss_adm >= 5 & nihss_adm <= 15 ~"Moderate stroke",
      nihss_adm >= 16 & nihss_adm <= 20 ~"Moderate to severe stroke",
      nihss_adm >= 21 & nihss_adm <= 42 ~"Severe stroke",
      TRUE ~ NA_character_
    )
  )
#View(mabp_data_chr)
sum(is.na(mabp_data_chr))

#Der tilføres kolonner som kigger på og definerer de variabler der er relevante.
final_mabp_data <- mabp_data_chr %>% #%>% betyder "send resultatet videre til næste funktion"
  mutate( #mutate() bruges til at oprette nye kolonner i et datasæt.
    below70mmHg_cum = rowSums(70 > select(., starts_with("map_", ignore.case = FALSE)),na.rm = TRUE), #Her vælges alle kolonner, der starter med "map_".Derefter undersøges for hver række om værdien er over eller under 70. Hvis den er under 70 tildeles en TRUE værdi og over 70 tildeles en FALSE værdi.rowSums() tæller antallet af TRUE-værdier.
    above95mmHg_cum = rowSums(95 < select(., starts_with("map_", ignore.case = FALSE)),na.rm = TRUE), #Hvis den er under 90 tildeles en FALSE værdi og over 90 tildeles en TRUE værdi.rowSums() tæller antallet af TRUE-værdier.
    below70mmHg = 2 < below70mmHg_cum, #below70mmHg_cum = Antal MAP-målinger under 70 mmHg og below70mmHg = TRUE hvis der er mere end 2 målinger under 70
    above95mmHg = 2 < above95mmHg_cum, #above90mmHg_cum = Antal MAP-målinger over 90 mmHg og above90mmHg = TRUE hvis der er mere end 2 målinger over 90
    outs7095mmHg = 2 < above95mmHg_cum | 2 < below70mmHg_cum, #outs70100mmHg = TRUE hvis der er mere end 2 målinger uden for området og above 90mmHg_cum = Antal MAP-målinger over 90 mmHg og below70mmHg_cum = Antal MAP-målinger under 70 mmHg
    good_functional_outcome = mrs_3m < 3 #good_functional_outcome = TRUE hvis mRS efter 3 måneder er mindre end 3
  )
#View(final_mabp_data)

names(final_mabp_data)

###############
###Table one###
###############

vars <- c("sex_chr",
         "age",
         "SBP_baseline",
         "MAP_baseline",
         "nihss_chr",
         "diabates_chr",
         "hypertension_chr")

factorVars <- c("sex_chr",
               "nihss_chr",
               "diabates_chr",
               "hypertension_chr")

(table1 <- CreateTableOne(
  vars = vars,
  strata = "outs7095mmHg",
  factorVars = factorVars,
  data = final_mabp_data,
  addOverall = TRUE,
  test = FALSE
))

#Printer en html tabel
table1 <- print(
  table1,
  cramVars = c("sex_chr"),
  #showAllLevels = TRUE,
  printToggle = TRUE
)


