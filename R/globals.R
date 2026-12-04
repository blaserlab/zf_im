# set the figure device
device <- "pdf"
default_gt_formats <- c("docx", "png")
# provides save_table_outputs() for the R/tables scripts
source(here::here("R", "helper_fxns", "source_gt_helper.R"))
source(here::here("R", "helper_fxns", "mysave.R"))
## default palette
palette_name = "Dark2"

# shared config -------------------------------------------------------------
# max image dimension (px) used to split "normal" vs. oversized chem_screen
# images; shared by cht_cutoff.R and own_db_hw_scatter.R.
CHOSEN_CUTOFF <- 2048

# graphical parameters ####
main_fontsize <- 9
axis_title_fontsize <- 9
axis_text_fontsize <- 8
strip_text_fontsize <- 8.5
legend_title_fontsize <- 9
legend_text_fontsize <- 8
title_fontsize <- 10
subtitle_fontsize <- 8.5
caption_fontsize <- 7.5

theme_set(
  theme_cowplot(font_size = main_fontsize) +
    theme(
      axis.title = element_text(size = axis_title_fontsize),
      axis.text = element_text(size = axis_text_fontsize),
      strip.text = element_text(size = strip_text_fontsize),
      legend.title = element_text(size = legend_title_fontsize),
      legend.text = element_text(size = legend_text_fontsize),
      plot.title = element_text(size = title_fontsize, face = "bold"),
      plot.subtitle = element_text(size = subtitle_fontsize),
      plot.caption = element_text(size = caption_fontsize),
      legend.key.size = unit(0.7, "lines"),
      legend.spacing.y = unit(0.2, "lines"),
      strip.background = element_blank()
    )
)

theme_x30 <- theme(
  axis.text.x = element_text(
    size = axis_text_fontsize,
    angle = -30,
    hjust = 0,
    vjust = 1
  )
)

## to fix rotation issue https://stackoverflow.com/questions/70791096/x-axis-labels-cut-off-in-ggplot-when-rotating
margin_spacer_right <- function(x) {
  labs <- levels(x)
  right_length <- nchar(labs[length(labs)])

  if (right_length > 4) {
    (right_length - 4) * 4
  } else {
    0
  }
}

update_geom_defaults("point", list(size = 1.3, stroke = 0.25))
update_geom_defaults("line",  list(linewidth = 0.4))
update_geom_defaults("segment", list(linewidth = 0.4))
update_geom_defaults("boxplot", list(linewidth = 0.4, outlier.size = 0.9))
update_geom_defaults("text", list(size = 3.0))


# analysis configurations -------------------------------------------------
# use this section to set graphical themes, color palettes, etc.

method_color_map <- c(
  "stardist"     = "#009E73",
  "stardist_noscale" = "#99D8C7",
  "stardist_50" = "#00543D",
  "stardist_75" = "#33B18F",
  "stardist_100" = "#99D8C7",
  "micro_sam"    = "#D55E00",
  "combined"   = "#CC79A7",
  "keyence"      = "#E41A1C",
  "chem_screen"  = "#B8860B",
  "chem_screen_large" = "#533c05",
  "cellpose_sam" = "#0072B2",
  "own_method" = "#CC79A7",
  "uw" = "#984EA3",
  "interhuman" = "grey55"
)

method_label_map <- c(
  "stardist"    = "StarDist",
  "stardist_noscale" = "StarDist (NS)",
  "stardist_50" = "StarDist (50%)",
  "stardist_75" = "StarDist (75%)",
  "stardist_100" = "StarDist (100%)",
  "micro_sam"   = "microSAM",
  "combined"  = "In-Lab",
  "chem_screen" = "In-Lab",
  "keyence"     = "In-Lab",
  "cellpose_sam"= "Cellpose-SAM",
  "interhuman" = "Human\nagreement",
  "uw"      = "Cross Genotype (Alt Micrscope, Reporter)",
  "own_method" = "U-Net Based",
  "model_spec" = "Dataset\nspecific",
  "combined" = "Combined"
)

short_dataset_map <- c(
  "keyence"     = "Keyence",
  "chem_screen" = "Opera Phenix",
  "combined" = "Combined",
  "uw"          = "Out-of-Domain"
)

inst_label_map <- c(
  "recop" = "Cellpose",
  "cc"    = "CC",
  "fps"   = "Watershed"
)

metric_hash <- c(
  'ap'=" Per-Image Precision",
  'tp'="True Positive",
  'fp'="False Positive",
  'fn'="False Negative",
  'recall'="Per-Image  Recall",
  'f1' = "Per-Image F-1",
  'dc'= "DICE coefficient",
  'loss' = "Weighted Loss",
  'f1_per_img'="Mean F1 per Image",
  'prec_per_img'="Mean Precision per Image",
  'recall_per_img'="Mean Recall per Image"
)

variants = c("no_scale", "full_img", "cht", "patchwise")

variant_label_map = c(
  interhuman = "Interhuman",
  no_scale = "No Rescale: Full-img",
  full_img = "Rescaled: Full-img",
  cht = "CHT crop",
  patchwise = "CHT + Patch",
  own_method = "U-Net Based"
)
variant_color_map <- c(
  interhuman = "grey55",
  no_scale   = "#1B9E77",
  full_img   = "#D95F02",
  cht        = "#7570B3",
  patchwise  = "#E7298A",
  own_method = "#CC79A7"
)

method_order <- c(
  "interhuman", "chem_screen", "keyence", "combined",
  "own_method", "cellpose_sam", "micro_sam", "stardist",
  "stardist_noscale",
  "stardist_50", "stardist_75", "stardist_100"
)

dataset_order = c("keyence", "chem_screen", "combined")

## shared across latency_sgl_img_f1_scatter.R and gpu_combined_cost_barplot.R
input_type_order <- c("full_img", "cht_crop", "patchwise")

input_type_label_map <- c(full_img = "Full-img", cht_crop = "CHT crop", patchwise = "CHT+Patch")

loss_color_map <- setNames(
  RColorBrewer::brewer.pal(4, "Dark2"),
  c("tversky", "soft_dice", "weighted_bce", "dice_bce")
)

loss_fxn_map <- c(
  'tversky'= 'Tversky .3/.7',
  'soft_dice' = 'Dice',
  'weighted_bce' ="WM BCE",
  'dice_bce' = 'Dice+BCE'
)

## Best U-Net run per dataset, chosen on tuning-set F1 (best_score), never on
## test-set results.
best_json_path_per_dataset <- own_hspc_metrics_all |>
  distinct(dataset, best_json_path, best_score) |>
  group_by(dataset) |>
  slice_max(order_by = best_score, n = 1, with_ties = FALSE) |>
  ungroup() |>
  pull(best_json_path) |>
  as.list()

best_current_own_runs <- own_hspc_validation_all |>
  filter(inst_seg_type == "fps" & abs(threshold - 0.5) < 1e-3 & best_json_path %in% best_json_path_per_dataset) |>
  mutate(
    method = "own_method",
    count = tp + fn,
    recall = if_else(tp + fn == 0, 0, tp / (tp + fn)),
    precision = if_else(tp + fp == 0, 0, tp / (tp + fp)),
    f1 = if_else(precision + recall == 0, 0, 2 * precision * recall / (precision + recall)),
    ap = if_else(tp + fp + fn == 0, 0, tp / (tp + fp + fn))
  )

## The data package's plot_metrics_tbl carries U-Net rows from a different run
## selection; replace them with per-image test results of the tuning-selected
## runs so every consumer (Fig. 4B, latency/F1 scatter) agrees.
plot_metrics_tbl <- plot_metrics_tbl |>
  filter(method != "own_method") |>
  bind_rows(
    best_current_own_runs |>
      transmute(
        file,
        method = factor("own_method", levels = levels(plot_metrics_tbl$method)),
        dataset = factor(dataset, levels = levels(plot_metrics_tbl$dataset)),
        plot_variant = "own_method",
        f1
      )
  )

## Same for training cost: the packaged own_met_summary reflects the old
## test-selected runs, so recompute it from the tuning-selected runs.
own_met_summary <- own_hspc_runtime_all |>
  filter(best_json_path %in% best_json_path_per_dataset) |>
  summarise(
    method = "own_method",
    variant = "own_method",
    total_epoch_seconds = sum(epoch_seconds),
    gpu_gb_seconds = sum(epoch_seconds * gpu_vram_peak_gb),
    gpu_gb_hours = gpu_gb_seconds / 3600,
    mean_gpu_vram_gb_weighted = gpu_gb_seconds / total_epoch_seconds,
    mean_train_param = mean(trainable_parameters),
    .by = c(dataset, best_json_path)
  ) |>
  left_join(
    best_current_own_runs |> summarise(mean_f1 = mean(f1), .by = best_json_path),
    by = "best_json_path"
  ) |>
  select(method, variant, dataset, mean_f1, total_epoch_seconds, gpu_gb_seconds,
         gpu_gb_hours, mean_gpu_vram_gb_weighted, mean_train_param)

## unique roots
val_roots <- unique(full_img_ns_met_df$root_name)
k_val_roots <- val_roots[grepl("^runx_mcherry", val_roots)]
cs_val_roots <- val_roots[!grepl("^runx_mcherry", val_roots)]
rm(val_roots)

## color hash for gen ds comparision
## gen_ds_pal and gen_ds_membership are provided by zfcht.cellcounter.datapkg
## (see inst/data-raw/gen_ds_colors.R in that package for their source)

# Objects consumed by more than one script in R/figs/staging/ (including
# cases where the originating script needs the object for its own figure
# *and* a sibling script needs it too). Sourced from R/globals.R, after the
# color/label maps and dataset-order vectors it depends on are defined there.
#
# plot_metrics_tbl, best_gen_sgl_img_latency_df, best_own_method_throughput,
# best_gen_throughput_df, cellpose_sam_res/stardist_res/ms_sam_res,
# met_summary_gen_swp, and own_met_summary are provided directly by the
# attached zfcht.cellcounter.datapkg (>= 0.0.0.9042) rather than computed
# here; see that package's inst/data-raw/plot_metrics_tbl.R,
# latency_throughput_best_runs.R, generalist_best_run_summaries.R, and
# gpu_cost_summaries.R for the derivation logic.

# ---- used by f1_across_variants_upd.R's deliverable plot and by
#      latency_sgl_img_f1_scatter.R ----
#
# plot_metrics_tbl comes from the data package. variant_metrics_tbl_scale is
# an intermediate step toward plot_metrics_tbl in the data package's
# inst/data-raw/plot_metrics_tbl.R, but (unlike the other intermediates in
# that derivation) it is *also* consumed directly by
# gpu_combined_cost_barplot.R's generalist_f1_df. Recomputed here rather than
# added as a second data package export, since it's cheap and
# gen_comp_pw_full_img_met_df is already attached directly.
variant_metrics_tbl_scale <- gen_comp_pw_full_img_met_df |>
  dplyr::filter(variant %in% variants, method != "interhuman") |>
  dplyr::mutate(plot_variant = variant)

# ---- used by sup_latency_throughput_tbl.R's own tables and by
#      latency_sgl_img_f1_scatter.R ----
#
# best_gen_sgl_img_latency_df, best_own_method_throughput, and
# best_gen_throughput_df come from the data package.

# ---- used by generalist_inference.R's own deliverable plot, and by
#      generalist_inf_best.R / sup_generalist_inf.R ----

inf_dataset_map <- c(
  keyence = "Keyence",
  chem_screen = "Opera Phenix\n(Cropped to CHT)"
)

inf_dataset_order <- names(inf_dataset_map)

# cellpose_sam_res, stardist_res, and ms_sam_res (the
# summarise_and_get_best_run_df() results for each generalist model's
# parameter sweep) come from the data package; only the small $summary_df
# extraction stays here since stardist_summary / cellpose_sam_summary /
# ms_summary are the names consumed downstream.
cellpose_sam_summary <- cellpose_sam_res$summary_df
stardist_summary <- stardist_res$summary_df
ms_summary <- ms_sam_res$summary_df

# ---- used by gpu_combined_cost_barplot.R's hspc_cost_summary ----
#
# met_summary_gen_swp and own_met_summary come from the data package.

# Default export directories. R/local_configs.R can override either destination.
figs_out <- here::here("outputs", "figures")
tables_out <- here::here("outputs", "tables")
if (fs::file_exists(here::here("R", "local_configs.R"))) {
  source(here::here("R", "local_configs.R"))
}
