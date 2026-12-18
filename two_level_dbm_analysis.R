library(lme4)
  library(lmerTest)
  library(ggplot2)
  library(RMINC)
  library(dplyr)
  library(viridis)
  library(ggeffects)
  library(grid)
  library(tidyverse)
  library(MRIcrotome)
  library(magrittr)
  library(ggplot2)
  library(RMINC)
  library(lme4)
  library(plyr)
  library(splines)
  library(grid)
  library(tidyverse)
  library(MRIcrotome)
  library(magrittr)
  library(effects)
  library(lmerTest)

df <- read.csv(file = "data_jacobian.csv", head = TRUE, sep = ",")

# set mouse as a factor
df$mouse = as.factor(df$mouse)

#set treatment as a factor
df$treatment = as.factor(df$treatment)

# set mom_ID as a factor
df$mom_ID = as.factor(df$mom_ID)

df$sex = as.factor(df$sex)
df$sex = relevel(df$sex, ref = "M")
#set male as default for comparison

model <- mincLmer(absjac ~ treatment*day + sex + (1|mouse) + (1|mom_ID) , df, mask = mask)
quickfdr2 = mincFDR(mincLmerEstimateDF(model))
quickfdr2

model = mincLmerEstimateDF(modelbed_M)
thresholds = attr(mincFDR(modelbed_M), "thresholds")
print(thresholds)

library(carData)
library(effects)
# 1. Extract voxel values *hunt for voxel
df$rawjac <- mincGetWorldVoxel(filenames = df$absjac, -0.7, -0.0, 2.1)
df <- df %>%
  select(
    mom_ID,
    mouse,
    ID,
    treatment,
    sex,
    day,
    weight,
    reljac,
    absjac,
    rawjac
  )
library(dplyr)

mean_voxel <- df %>%
  filter(day == 3) %>%
  group_by(treatment) %>%
  dplyr::summarise(
    baseline_mean = mean(rawjac, na.rm = TRUE)
  )
mean_voxel
df <- df %>%
  left_join(mean_voxel, by = "treatment")
names(df)
df <- df %>%
  mutate(
    voxel_centered = rawjac - baseline_mean
  )
df <- df %>%
  mutate(
    voxel_pct_change = 100 * (exp(voxel_centered) - 1)
  )
head(
  df[, c(
    "treatment",
    "day",
    "rawjac",
    "baseline_mean",
    "voxel_centered",
    "voxel_pct_change"
  )]
)
df %>%
  filter(day == 3) %>%
  group_by(treatment) %>%
  dplyr::summarise(
    mean_pct = mean(voxel_pct_change),
    N = dplyr::n()
  )
class(df$day)
library(lme4)
library(effects)

pct_model <- lmer(
  voxel_pct_change ~ treatment * day + sex +
    (1|mom_ID) + (1|mouse),
  data = df
)
summary(pct_model)
fitdata_pct <- as.data.frame(
  Effect(
    c("treatment", "day"),
    pct_model,
    xlevels = list(
      day = seq(3, 9, by = 0.1)
    )
  )
)
head(fitdata_pct)
tail(fitdata_pct)
summary(pct_model)

ggplot() +
  
  geom_point(
    data = df,
    aes(
      x = day,
      y = voxel_pct_change,
      color = treatment,
      shape = sex
    ),
    alpha = 0.4,
    size = 2,
    position = position_jitter(
      width = 0.15,
      height = 0
    )
  ) +
  
  geom_ribbon(
    data = fitdata_pct,
    aes(
      x = day,
      ymin = lower,
      ymax = upper,
      fill = treatment
    ),
    alpha = 0.2
  ) +
  
  geom_line(
    data = fitdata_pct,
    aes(
      x = day,
      y = fit,
      color = treatment
    ),
    linewidth = 1.5
  ) +
  
  scale_color_manual(
    values = c(
      "SAL" = "#6aa84f",
      "2.5" = "#ebb464", "5" = "#ce057b", "7.5" = "#0000FF"
    )
  ) +
  
  scale_fill_manual(
    values = c(
      "SAL" = "#6aa84f",
      "2.5" = "#ebb464", "5" = "#ce057b", "7.5" = "#0000FF"
    )
  ) +
  
  scale_x_continuous(
    breaks = c(3,5,7,9)
  ) +
  
  labs(
    x = "Postnatal Day",
    y = "Volume Change from Baseline (%)",
    color = "Treatment",
    fill = "Treatment",
    title = "Peak Voxel in Left CA1 of Hippocampus"
  ) +
  
  theme_classic(base_size = 16)

