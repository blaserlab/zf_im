### possible figures for increase F1 over n_train_imgs for UW and in-lab GFP iamges
plot_train_size_performance <- function(
    metrics_df,
    y_var = f1,
    plot_title = NULL,
    y_label = "Per-image F1"
) {

  y_var <- enquo(y_var)

  metrics_df |>
    mutate(
      model_combo = paste0(
        "HSPC starting model: ", hspc_model,
        "\nCHT starting model: ", cht_model
      ),
      n_train_imgs = factor(n_train_imgs)
    ) |>
    ggplot(aes(
      x = n_train_imgs,
      y = !!y_var
    )) +
    geom_jitter(
      width = 0.12,
      height = 0,
      size = 2,
      alpha = 0.75,
      color = "black"
    ) +
    facet_wrap(~ model_combo) +
    scale_y_continuous(
      breaks = c(0, 0.25, 0.50, 0.75, 1.00),
      labels = c("0", "0.25", "0.50", "0.75", "1.00"),
      expand = expansion(mult = c(0.01, 0.02))
    ) +
    coord_cartesian(ylim = c(0, 1.02)) +
    labs(
      title = plot_title,
      x = "Number of training images",
      y = y_label
    ) +
    theme(
      legend.position = "none"
      )
}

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
