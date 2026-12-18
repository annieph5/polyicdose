install.packages(c(
  "lme4",
  "lmerTest",
  "emmeans",
  "dplyr",
  "purrr",
  "broom.mixed",
  "car",
  "readxl"
))
install.packages("ggplot2")
library(lme4)
library(lmerTest)
library(emmeans)
library(dplyr)
library(ggplot2)

dat <- read.csv("project1iba1.csv")
acc <- dat %>%
  filter(ROI == "ACC")

acc_model <- lmer(
  slice_value ~ treatment + sex + (1|ID) + (1|litter),
  data = acc
)

summary(acc_model)
acc$treatment <- factor(
  acc$treatment,
  levels = c("sal", "2.5", "5", "7.5")
)
unique(acc$treatment)

ggplot(acc,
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
  labs(title = "ACC IBA1 Count", 
       x = "Treatment",
       y = "IBA1+ Cells",
       shape = "Sex"
  )  + theme_classic() + theme(
    axis.title = element_text(size = 20),
    axis.text = element_text(size = 18),
    plot.title = element_text(size = 20, face = "bold"),
    legend.title = element_text(size = 18),
    legend.text = element_text(size = 18)
  ) +
  scale_color_manual(
    values = c(
      "sal" = "#6aa84f",
      "2.5" = "#ebb464",
      "5"   = "#ce057b",
      "7.5" = "#0000FF")) 

dg <- dat %>%
  filter(ROI == "DG")
dg$treatment <- factor(
  dg$treatment,
  levels = c("sal", "2.5", "5", "7.5")
)
unique(dg$treatment)
dg_model <- lmer(
  slice_value ~ treatment + sex + (1|ID) + (1|litter),
  data = dg
)

summary(dg_model)

ggplot(dg,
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
  labs(title = "Dentate Gyrus IBA1 Count", 
       x = "Treatment",
       y = "IBA1+ Cells",
       shape = "Sex"
  )  + theme_classic() + theme(
    axis.title = element_text(size = 20),
    axis.text = element_text(size = 18),
    plot.title = element_text(size = 20, face = "bold"),
    legend.title = element_text(size = 18),
    legend.text = element_text(size = 18)
  ) +
  scale_color_manual(
    values = c(
      "sal" = "#6aa84f",
      "2.5" = "#ebb464",
      "5"   = "#ce057b",
      "7.5" = "#0000FF")) 

s1 <- dat %>%
  filter(ROI == "S1")
s1$treatment <- factor(
  s1$treatment,
  levels = c("sal", "2.5", "5", "7.5")
)
unique(s1$treatment)

s1_model <- lmer(
  slice_value ~ treatment + sex + (1|ID) + (1|litter),
  data = s1
)

summary(s1_model)

ggplot(s1,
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
  labs(title = "S1 IBA1 Count", 
       x = "Treatment",
       y = "IBA1+ Cells",
       shape = "Sex"
  )  + theme_classic() + theme(
    axis.title = element_text(size = 20),
    axis.text = element_text(size = 18),
    plot.title = element_text(size = 20, face = "bold"),
    legend.title = element_text(size = 18),
    legend.text = element_text(size = 18)
  ) +
 scale_color_manual(
      values = c(
        "sal" = "#6aa84f",
        "2.5" = "#ebb464",
        "5"   = "#ce057b",
        "7.5" = "#0000FF")) + scale_y_continuous(
          limits = c(20, 80),
          breaks = seq(20, 80, 20)
        )


