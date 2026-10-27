### possible figures for increase F1 over n_train_imgs for UW and in-lab GFP iamges
plot_one_training_curve <- function(
    metrics_df,
    hspc_model_keep,
    cht_model_keep,
    y_var = f1,
    plot_title = NULL,
    y_label = "Per-image F1 @ IoU 0.5"
) {

  y_var <- enquo(y_var)

  metrics_df |>
    dplyr::filter(
      hspc_model == hspc_model_keep,
      cht_model == cht_model_keep
    ) |>
    dplyr::mutate(
      n_train_imgs = factor(n_train_imgs)
    ) |>
    ggplot(aes(
      x = n_train_imgs,
      y = !!y_var
    )) +
    geom_jitter(width = 0.08, size = 1.8) +
    stat_summary(
      aes(group = 1),
      fun = median,
      geom = "line",
      linewidth = 0.6,
      linetype = "dashed"
    ) +
    labs(
      x = "Training images",
      y = "F1 per image"
    ) +
    coord_cartesian(ylim = c(0, 1))
  }
