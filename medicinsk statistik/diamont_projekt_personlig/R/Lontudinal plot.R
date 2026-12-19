###########
##Library##
###########
library(emmeans)
library(ggplot2)
library(tidyr)

library(dplyr)


#############
##Load Data##
#############

HbA1c_final <- readRDS("./GeneratedData/HbA1c_final.rds")
View(HbA1c_final)

##############
##Data Clean##
##############

HbA1c_final <- HbA1c_final %>%
  mutate(
    RandomiseringGruppeTekst = dplyr::recode(
      RandomiseringGruppeTekst,
      "Kontrol" = "Control",
      "Intervention" = "Intervention"
    )
  )

View(HbA1c_final)

######################
##Visualisering plot##
######################
#HbA1c: Baseline vs Follow-up

#Omdanner datasættet til langt format
library(dplyr)
library(tidyr)

hb_plot_mean <- HbA1c_final %>%
  pivot_longer(
    cols = c(HbA1cBaseline, HbA1cFollowUp),
    names_to = "Tidspunkt",
    values_to = "HbA1c"
  ) %>%
  group_by(RandomiseringGruppeTekst, Tidspunkt) %>%
  summarise(
    mean = mean(HbA1c, na.rm = TRUE),
    median = median(HbA1c, na.rm = TRUE),
    sd = sd(HbA1c, na.rm = TRUE),
    n = sum(!is.na(HbA1c)),
    SE = sd / sqrt(n),
    CI = qt(0.975, df = n - 1) * SE,
    lower_CI = mean - CI,
    upper_CI = mean + CI,
    .groups = "drop"
  )

hb_plot_mean


#Beregner gennemsnittet for hver gruppe ved hvert tidspunkt
hb_pvalue <- HbA1c_final %>%
  group_by(RandomiseringGruppeTekst) %>%
  summarise(
    p_value = t.test(
      HbA1cBaseline,
      HbA1cFollowUp,
      paired = TRUE
    )$p.value,
    .groups = "drop"
  )

hb_pvalue

hb_plot_mean <- hb_plot_mean %>%
  left_join(
    hb_pvalue,
    by = "RandomiseringGruppeTekst"
  )

hb_plot_mean

#Laver selve grafen
hb_plot <- ggplot(
  hb_plot_mean,
  aes(
    x = Tidspunkt,
    y = mean,
    colour = RandomiseringGruppeTekst,
    group = RandomiseringGruppeTekst
  )
) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +

  # 95% konfidensintervaller
  geom_errorbar(
    aes(
      ymin = lower_CI,
      ymax = upper_CI
    ),
    width = 0.08,
    linewidth = 0.8
  ) +

  scale_x_discrete(
    limits = c("Baseline", "Follow-up")
  ) +
  scale_y_continuous(
    breaks = seq(50, 70, by = 5)
  ) +

  scale_colour_jco(
    breaks = c("Control", "Intervention"),
    labels = c("Standard of care (control)",
               "Telemonitoring (intervention)")
  ) +

  guides(colour = guide_legend(nrow = 2)) +

  labs(
    title = "Mean HbA1c at baseline and follow-up",
    x = "Time",
    y = "Mean HbA1c (mmol/mol)",
    colour = NULL
  ) +

  theme_classic(base_family = "serif", base_size = 11) +
  theme(
    legend.position = "bottom",
    axis.title = element_text(face = "bold"),
    plot.title = element_text(face = "bold", hjust = 0.5)
  )

hb_plot

ggsave("Figures/longitudinal.pdf", hb_plot, width = 7, height = 5.5)


#Save plot
ggsave(
  "../Figures/HbA1c_baseline_followup.png",
  width = 8,
  height = 6,
  dpi = 300
)

