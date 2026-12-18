library(lme4)
library(lmerTest)
library(dplyr)
library(viridis)
library(ggplot2)
library(ggpubr)
library(effects)
library(splines)

dat <- read.csv("project1neun.csv")

acc <- dat %>%
  filter(ROI == "ACC")
acc$treatment <- factor(
  acc$treatment,
  levels = c("sal", "2.5", "5", "7.5")
)
unique(acc$treatment)
acc_model <- lmer(
  slice_value ~ treatment + sex + (1|ID) + (1|litter),
  data = acc
)

summary(acc_model)

ggplot(acc, aes(x = slice_value)) +
  geom_histogram(bins = 12, fill = "#497B9C", color = "white") +
  facet_wrap(
    ~ treatment,
    nrow = 1,
    labeller = as_labeller(c(
      "sal" = "Saline",
      "2.5" = "2.5 mg/kg",
      "5"   = "5 mg/kg",
      "7.5" = "7.5 mg/kg"
    ))
  ) +
  labs(
    title = "ACC NeuN+ Cell Count",
    x = "NeuN-positive cell count per slice",
    y = "Number of slices"
  ) +
  theme_classic(base_size = 12)


dg_data <- dat %>%
  filter(ROI == "DG")
dg_data$treatment <- factor(
  dg_data$treatment,
  levels = c("sal", "2.5", "5", "7.5")
)
unique(dg_data$treatment)
dg_model <- lmer(
  slice_value ~ treatment + sex + (1|ID) + (1|litter),
  data = dg_data
)

ggplot(dg_data,
       aes(x = treatment,
           y = slice_value, color = treatment)) +
  
  geom_boxplot(
    outlier.shape = NA,
    width = 0.6, linewidth = 0.9
  ) +
  
  geom_jitter(
    aes(shape = sex),
    width = 0.1,
    size = 3
  )  +
  guides(
    color = "none"
  ) +
  labs(title = "Dentate Gyrus NeuN Count", 
       x = "Treatment",
       y = "NeuN+ Cells",
       shape = "Sex"
  )  + theme_classic() + theme(
    axis.title = element_text(size = 16),
    axis.text = element_text(size = 14),
    plot.title = element_text(size = 18, face = "bold"),
    legend.title = element_text(size = 14),
    legend.text = element_text(size = 12)
  ) +
  scale_color_manual(
    values = c(
      "sal" = "#6aa84f",
      "2.5" = "#ebb464",
      "5"   = "#ce057b",
      "7.5" = "#0000FF")) 

s1_data <- dat %>%
  filter(ROI == "S1")




s1_data$treatment <- factor(
  s1_data$treatment,
  levels = c("sal", "2.5", "5", "7.5")
)

s1_model <- lmer(
  slice_value ~ treatment + sex + (1|ID) + (1|litter),
  data = s1_data
)

summary(s1_model)

ggplot(s1_data,
       aes(x = treatment,
           y = slice_value, color = treatment)) +
  
  geom_boxplot(
    outlier.shape = NA,
    width = 0.6, linewidth = 0.9
  ) +
  
  geom_jitter(
    aes(shape = sex),
    width = 0.1,
    size = 3
  )  +
  guides(
    color = "none"
  ) +
  labs(title = "Primary Somatosensory Cortex NeuN Count", 
       x = "Treatment",
       y = "NeuN+ Cells",
       shape = "Sex"
  )  + theme_classic() + theme(
    axis.title = element_text(size = 16),
    axis.text = element_text(size = 14),
    plot.title = element_text(size = 18, face = "bold"),
    legend.title = element_text(size = 14),
    legend.text = element_text(size = 12)
  ) +
  scale_color_manual(
    values = c(
      "sal" = "#6aa84f",
      "2.5" = "#ebb464",
      "5"   = "#ce057b",
      "7.5" = "#0000FF")) 

summary(dg_model)
