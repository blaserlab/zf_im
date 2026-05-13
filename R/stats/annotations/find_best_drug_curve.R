library(tidyverse)

file <- "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/12092025_images_and_analysis/08292025_and_12092025_analysis.csv"
konur_drug_counts <- read_csv(file)


konur_drug_counts |>
  filter(usable == TRUE) |>
  ggplot(aes(x = concentration, y = mcherry_score, color = treatment)) +
  geom_point(alpha = 0.5, size = 2) +
  stat_summary(
    aes(group = treatment),
    fun = mean,
    geom = "line",
    linewidth = 1.1
  ) +
  stat_summary(
    fun = mean,
    geom = "point",
    size = 3
  ) +
  theme_classic() +
  facet_wrap(~treatment)
