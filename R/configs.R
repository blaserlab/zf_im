# output directories
figs_out <- "~/network/X/Labs/Blaser/staff/xavier/manuscripts/zf_im/figs/r_pdf"
tables_out <- "~/network/X/Labs/Blaser/staff/xavier/manuscripts/zf_im/figs/r_table"
# set the figure device
device <- "pdf"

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
      plot.margin = margin(1.5, 1.5, 1.5, 1.5),
      panel.spacing = unit(0.4, "lines"),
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

## for fig 1
gen_ds_patch_theme <- theme(
    axis.text.x = element_text(size = 5.5, angle = -45, hjust = 0, vjust = 1),
    legend.position = "none",
    )

options(Biostrings.coloring = F)

update_geom_defaults("point", list(size = 1.3, stroke = 0.25))
update_geom_defaults("line",  list(linewidth = 0.4))
update_geom_defaults("segment", list(linewidth = 0.4))
update_geom_defaults("boxplot", list(linewidth = 0.4, outlier.size = 0.9))
update_geom_defaults("text", list(size = 3.0))

# conflicts ---------------------------------------------------------------
# resolve conflicting function names here

conflict_prefer("filter", "dplyr")
conflict_prefer("lag", "dplyr")
conflict_prefer("select", "dplyr")
conflict_prefer("rename", "dplyr")
conflict_prefer("filter", "dplyr")
conflict_prefer("count", "dplyr")
conflict_prefer("setdiff", "base")
conflict_prefer("intersect", "base")
conflict_prefer("first", "dplyr")
conflict_prefer("slice", "dplyr")

# analysis configurations -------------------------------------------------
# use this section to set graphical themes, color palettes, etc.

source(here::here("R", "stats", "functions", "interhuman_agree_sum.R"))
source(here::here("R", "stats", "functions", "save_named_figs.R"))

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
  "micro_sam"   = "Micro-SAM",
  "combined"  = "In-Lab",
  "chem_screen" = "In-Lab",
  "keyence"     = "In-Lab",
  "cellpose_sam"= "Cellpose SAM",
  "interhuman" = "Human\nagreement",
  "uw"      = "Cross Genotype (Alt Micrscope, Reporter)",
  "own_method" = "U-Net Based",
  "model_spec" = "Dataset\nspecific",
  "combined" = "Combined"
)

long_method_label_map <- c(
  "stardist"    = "StarDist",
  "micro_sam"   = "Micro-SAM",
  "combined"  = "Custom (Combined)",
  "keyence"     = "In-Lab (Keyence Only)",
  "chem_screen" = "In-Lab (Chem-Screen Only)",
  "cellpose_sam"= "Cellpose SAM",
  "interhuman" = "Human\nagreement",
  "uw"      = "Cross Genotype (Alt Micrscope, Reporter)"
)

short_dataset_map <- c(
  "keyence"     = "Keyence",
  "chem_screen" = "Chem Screen",
  "combined" = "Combined",
  "uw"          = "Out-of-Domain"
)

inst_label_map <- c(
  "recop" = "Cellpose",
  "cc"    = "CC",
  "fps"   = "Watershed"
)
inst_levels <- c("recop", "cc", "fps")

inst_pattern_map <- c(
  "cc"    = "stripe",
  "recop" = "crosshatch",
  "fps"   = "none"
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
variant_shape_map <- c(
  patchwise = 15,  # square
  full_img = 16,   # filled circle
  cht = 17         # filled triangle
)

variant_color_map <- c(
  interhuman = "grey55",
  no_scale   = "#1B9E77", # Dark2 green
  full_img   = "#D95F02", # Dark2 orange
  cht        = "#7570B3", # Dark2 purple
  patchwise  = "#E7298A", # Dark2 pink/magenta
  own_method = "#CC79A7"  # keep U-Net color
)

method_order <- c(
  "interhuman", "chem_screen", "keyence", "combined",
  "own_method", "cellpose_sam", "micro_sam", "stardist",
  "stardist_noscale",
  "stardist_50", "stardist_75", "stardist_100"
)

dataset_order = c("keyence", "chem_screen", "combined")

loss_color_map <- setNames(
  brewer.pal(4, "Dark2"),
  c("tversky", "soft_dice", "weighted_bce", "dice_bce")
)

loss_fxn_map <- c(
  'tversky'= 'Tversky .3/.7',
  'soft_dice' = 'Dice',
  'weighted_bce' ="WM BCE",
  'dice_bce' = 'Dice+BCE'
)

## current hash for which generalist models were trained on what dataset
gen_model_train_set <- list(
  chem_screen = c("chem_screen"),
  keyence     = c("keyence"),
  micro_sam   = c("ctc","tissuenet","deepbacs",
                  "plantseg","neurips","dsb", "cellpose",
                  "omnipose","orgasegment","livecell","embedseg"),
  cellpose_sam = c("tissuenet","deepbacs",
                   "neurips","dsb","cellpose",
                   "omnipose","livecell"),
  stardist    = c("dsb")
)

## runs everytime -- gets our best models per group
best_json_path_per_dataset <- own_hspc_validation_all |>
  filter(inst_seg_type == "fps") |>
  filter(abs(threshold - 0.5) < 1e-3) |>
  mutate(
    recall = if_else(tp + fn == 0, 0, tp / (tp + fn)),
    precision = if_else(tp + fp == 0, 0, tp / (tp + fp)),
    f1 = if_else(precision + recall == 0, 0, 2 * precision * recall / (precision + recall)),
    ap = if_else(tp + fp + fn == 0, 0, tp / (tp + fp + fn))
  ) |>
  group_by(dataset, best_json_path) |>
  summarise(mean_f1 = mean(f1, na.rm = TRUE), .groups = "drop") |>
  group_by(dataset) |>
  slice_max(order_by = mean_f1, n = 1, with_ties = FALSE) |>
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

## unique roots
uniq_val_rts <- unique(full_img_ns_met_df$root_name)
k_val_roots <- uniq_val_rts[grepl("^runx_mcherry", uniq_val_rts)]
cs_val_roots <-  uniq_val_rts[!grepl("^runx_mcherry", uniq_val_rts)]

## color hash for gen ds comparision
## need to add to package
load("R/stats/intermed_files/gen_ds_pal.Rda")
load("R/stats/intermed_files/gen_ds_membership.Rda")
## consistent ordering of datasets
load("R/stats/intermed_files/rownames_gen_ds_heatmap.Rda")

## for interhuman results !!
## KEYENCE IMAGES
keyence_res <- calc_detection_metrics(keyence_annot_agmt, image_col = "root_name")
keyence_overall_tbl <- keyence_res$overall
keyence_per_image_tbl <- keyence_res$per_image

## CHEM SCREEN IMAGES
chem_screen_res <- calc_detection_metrics(chem_screen_annot_agmt, image_col = "root_name")
chem_screen_overall_tbl <- chem_screen_res$overall
chem_screen_per_image_tbl <- chem_screen_res$per_image

# source local configs ----------------------------------------------------
# these are sourced after main configs and will overwrite duplicate entries if
# present. The file local_configs.R is ignored by git and so is useful for user-
# specific configurations such as output directories or formatting.

fs::file_create("R/local_configs.R") # will not overwrite

source("R/pptx_configs.R")
source("R/local_configs.R")
source("R/figs/shared_plotting/cp_metric_plotting.R")
