library(lme4)
library(lmerTest)
library(dplyr)
library(viridis)
library(ggplot2)
library(ggpubr)
library(effects)
library(splines)
library(tidyverse)

dat <- read.csv("pupweights.csv")

scan_mod <- lmer(
  weight ~ total_scanned * day + sex + treatment +
    (1 | id) + (1 | litter_id),
  data = weight_long
)
treatment_plot <- ggplot() +
  geom_line(
    data = fitdata_mod,
    aes(
      x = day,
      y = fit,
      color = treatment,
      group = treatment
    ),
    linewidth = 2,
    alpha = 0.8
  ) +
  
  # 95% confidence interval around model fit
  geom_ribbon(
    data = fitdata_mod,
    aes(
      x = day,
      ymin = lower,
      ymax = upper,
      fill = treatment,
      group = treatment
    ),
    alpha = 0.25,
    color = NA
  ) +
  
  # Raw individual data
  geom_jitter(
    data = weight_long,
    aes(
      x = day,
      y = weight,
      color = treatment,
      shape = sex
    ),
    alpha = 0.6,
    size = 2,
    width = 0.15
  ) +
  
  scale_color_manual(
    "Treatment",
    values = c(
      "SAL" = "#6aa84f",
      "2.5" = "#ebb464",
      "5" = "#ce057b",
      "7.5" = "#0000FF"
    )
  ) +
  
  scale_fill_manual(
    "Treatment",
    values = c(
      "SAL" = "#6aa84f",
      "2.5" = "#ebb464",
      "5" = "#ce057b",
      "7.5" = "#0000FF"
    )
  ) +
  
  scale_shape_manual(
    "Sex",
    values = c(
      "M" = 16,
      "F" = 17
    )
  ) +
  
  labs(
    title = "Pup Weights by Treatment",
    x = "Postnatal Day",
    y = "Weight (g)"
  ) +
  
  scale_x_continuous(
    limits = c(3, 13),
    breaks = c(3, 5, 7, 9, 11, 13)
  ) +
  
  scale_y_continuous(
    limits = c(0, 8),
    breaks = seq(0, 8, 1)
  ) +
  
  theme_classic() +
  
  theme(
    axis.text = element_text(size = 16),
    axis.title = element_text(size = 18, face = "bold"),
    legend.text = element_text(size = 18),
    legend.title = element_text(size = 16),
    plot.title = element_text(
      hjust = 0.5,
      size = 20,
      face = "bold"
    )
  )

treatment_plot
