main <- function() {
  source(here::here("R", "helper_fxns", "by_n_train_gfp_uw.R"), local = TRUE)

  uw_none_df <- updated_uw_by_n_val_metrics |>
    dplyr::filter(run == "hspc_3em04_cht_3em04")

  none_start_uw_ablation_plot <- plot_one_training_curve(
    metrics_df = uw_none_df,
    hspc_model_keep = "none",
    cht_model_keep = "none",
    y_var = f1
  )

  look_at_twelve <- none_start_uw_ablation_plot$data |>
    dplyr::filter(n_train_imgs == 12) |>
    select(root_name, f1)

  look_at_two <- none_start_uw_ablation_plot$data |>
    dplyr::filter(n_train_imgs == 2) |>
    select(root_name, f1)


  return(none_start_uw_ablation_plot)
}

none_start_uw_ablation_plot <- main()

rm(main)
