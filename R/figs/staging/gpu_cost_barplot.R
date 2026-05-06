library(ggtext)

source(file.path(getwd(),"/R/figs/staging/gpu_cost_f1_scatter.R"))

library(tidytext)

variant_label_map_short <- c(
  "full_img" = "Full",
  "patchwise" = "Patch",
  "own_method" = "Patch",
  "cht" = "CHT",
  "crop_by_cht" = "CHT crop",
  "no_cht" = "No CHT",
  "original" = "Orig",
  "scaled_50" = "50%",
  "scaled_75" = "75%",
  "scaled_100" = "100%"
)


method_short_map <- c(
  "cellpose_sam" = "CP-SAM",
  "micro_sam" = "mSAM",
  "stardist" = "Sdist",
  "own_method" = "UNet"
)

bar_df <- rbind(own_met_summary, met_summary_gen_swp) |>
  dplyr::filter(
    !is.na(gpu_gb_hours),
    !is.na(method),
    !is.na(variant),
    !is.na(dataset)
  ) |>
  dplyr::mutate(
    dataset = factor(dataset, levels = c("keyence","chem_screen", "combined")),
    method_lab = dplyr::recode(method, !!!method_short_map),
    variant_lab = dplyr::recode(
      variant,
      !!!variant_label_map_short,
      .default = variant
    ),
    y_lab = paste(method_lab, variant_lab, sep = " | "),
    y_id_facet = tidytext::reorder_within(y_lab, gpu_gb_hours, dataset)
  )

gpu_cost_barplot <- ggplot(
  bar_df,
  aes(
    x = gpu_gb_hours,
    y = y_id_facet,
    fill = method
  )
) +
  geom_col() +
  scale_fill_manual(values = method_color_map) +
  scale_x_log10(labels = scales::label_number()) +
  tidytext::scale_y_reordered() +
  labs(
    x = "Peak GPU GB × hours",
    y = NULL,
    fill = "Method"
  ) +
  facet_wrap(
    ~ dataset,
    scales = "free_y",
    labeller = as_labeller(short_dataset_map)
  ) +
  theme(
    legend.position = "none"
  )
