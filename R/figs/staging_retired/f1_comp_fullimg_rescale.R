source(here::here("R", "figs", "helper_fxns", "source_per_img_metric_plotter.R"))

full_img_recaled_df <- gen_comp_pw_full_img_met_df |>
  filter(variant == "full_img")

f1_comp_fullimg_rescale <- plot_metrics_from_df (
  metrics_df = full_img_recaled_df,
  metrics = c("f1"),
  color_map = method_color_map,
  label_map = method_label_map,
  metric_map = metric_hash,
  method_order_in = method_order,
  dataset_order_in = dataset_order,
  return_table = FALSE
) +
  theme(legend.position = "none",
        plot.title = element_text(hjust = 0.5)) +
  labs(title = "Finetuning: Diameter-Normalized", x = NULL,
       y = "Per-Img F1 IoU 0.5") +
  scale_y_continuous(position = "left")
