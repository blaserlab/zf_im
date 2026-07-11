source(file.path(getwd(), "R/figs/staging/by_n_train_gfp_uw.R"))

uw_train_plot <- plot_one_training_curve(
  metrics_df = hspc_3em04_cht_3em04,
  hspc_model_keep = "none",
  cht_model_keep = "none",
  y_var = f1
)

gfp_train_plot <- plot_train_size_performance(
  metrics_df = gfp_by_n_val_metrics,
  y_var = f1,
  plot_title = "In-lab Runx1:GFP images",
  y_label = "Per-image F1"
)

uw_keyence_start_train_plot <- plot_one_training_curve(
  metrics_df = uw_by_n_val_metrics,
  hspc_model_keep = "none",
  cht_model_keep = "none",
  y_var = f1,
  plot_title = "Chemical screen images",
  y_label = "Per-image F1"
)

gfp_none_start_train_plot <- plot_one_training_curve(
  metrics_df = gfp_by_n_val_metrics,
  hspc_model_keep = "none",
  cht_model_keep = "none",
  y_var = f1,
  plot_title = "In-lab Runx1:GFP images",
  y_label = "Per-image F1"
)

