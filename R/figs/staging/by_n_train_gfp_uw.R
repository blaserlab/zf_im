### possible figures for increase F1 over n_train_imgs for UW and in-lab GFP iamges
library(tidyverse)
library(fs)

uw_train_plot <- uw_by_n_val_metrics |>
  mutate(
    model_combo = paste0(
      "HSPC starting model: ", hspc_model,
      "\nCHT starting model: ", cht_model
    ),
    n_train_imgs = factor(n_train_imgs)
  ) |>
  ggplot(aes(
    x = n_train_imgs,
    y = f1
  )) +
  geom_boxplot(
    outlier.shape = NA,
    fill = "grey85",
    color = "grey25",
    ) +
  geom_jitter(
    color = "black"
  ) +
  facet_wrap(~ model_combo) +
  labs(
    x = "Number of training images",
    y = "Per-Image F1"
  ) +
  theme(
    legend.position = "none"
    ) +
  theme_cowplot()

gfp_train_plot <- gfp_by_n_val_metrics |>
  mutate(
    model_combo = paste0(
      "HSPC starting model: ", hspc_model,
      "\nCHT starting model: ", cht_model
    ),
    n_train_imgs = factor(n_train_imgs)
  ) |>
  ggplot(aes(
    x = n_train_imgs,
    y = f1
  )) +
  geom_boxplot(
    outlier.shape = NA,
    fill = "grey85",
    color = "grey25",
  ) +
  geom_jitter(
    color = "black"
  ) +
  facet_wrap(~ model_combo) +
  labs(
    x = "Number of training images",
    y = "Per-Image F1",
    main = "In Lab Runx1:GFP"
  ) +
  theme(
    legend.position = "none"
  ) +
  theme_cowplot()

