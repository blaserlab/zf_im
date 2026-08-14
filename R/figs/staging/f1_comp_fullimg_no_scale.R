source(here::here("R", "figs", "helper_fxns", "source_per_img_metric_plotter.R"))

f1_comp_fullimg_no_scale <- plot_metrics_from_df (
  metrics_df = full_img_ns_met_df,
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
  labs(title = NULL, x = NULL,
       y = "F1 @ IoU 0.5") +
  scale_y_continuous(position = "left")

