
# output directories
figs_out <- "~/network/X/Labs/Blaser/staff/xavier/manuscripts/zf_im/figs/r_pdf"
tables_out <- "~/network/X/Labs/Blaser/staff/xavier/manuscripts/zf_im/figs/r_table"
# set the figure device
device <- "pdf"

# graphical parameters ####
main_fontsize = 10
theme_set(
  theme_cowplot(font_size = main_fontsize) +
    theme(
      axis.title = element_text(size = 10),
      axis.text = element_text(size = 8.5),
      strip.text = element_text(size = 8.5),
      legend.title = element_text(size = 9),
      legend.text = element_text(size = 8.5),
      plot.title = element_text(size = 10, face = "bold"),
      plot.subtitle = element_text(size = 8.5),
      plot.caption = element_text(size = 7.5),
      plot.margin = margin(1.5, 1.5, 1.5, 1.5),
      panel.spacing = unit(0.4, "lines"),
      legend.key.size = unit(0.55, "lines"),
      legend.spacing.y = unit(0.15, "lines"),
      strip.background = element_blank()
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
    axis.text.x = element_text(size = 6.5, angle = -45, hjust = 0, vjust = 1),
    legend.position = "none",
    )

options(Biostrings.coloring = F)

update_geom_defaults("point", list(size = 1.2, stroke = 0.2))
update_geom_defaults("line",  list(linewidth = 0.35))
update_geom_defaults("segment", list(linewidth = 0.35))
update_geom_defaults("boxplot", list(linewidth = 0.35, outlier.size = 0.8))
update_geom_defaults("text", list(size = 2.8))



# conflicts ---------------------------------------------------------------
# resolve conflicting function names here

conflict_prefer("filter", "dplyr")
conflict_prefer("lag", "dplyr")
conflict_prefer("select", "dplyr")
conflict_prefer("rename", "dplyr")
conflict_prefer("count", "dplyr")
conflict_prefer("setdiff", "base")
<<<<<<< HEAD
conflict_prefer("intersect", "base")
=======
conflicted::conflicts_prefer(base::intersect)
>>>>>>> 657e1c9d8e4b101075f25e29d9e449deee3c019e

# analysis configurations -------------------------------------------------
# use this section to set graphical themes, color palettes, etc.

source(here::here("R", "stats", "functions", "interhuman_agree_sum.R"))
source(here::here("R", "stats", "functions", "save_named_figs.R"))
source(here::here("R", "figs", "shared_plotting", "metric_violin_plot.R"))
method_color_map <- c(
  "stardist"     = "#009E73",
  "stardist_50" = "#00543D",
  "stardist_75" = "#33B18F",
  "stardist_100" = "#99D8C7",
  "micro_sam"    = "#D55E00",
  "combined"   = "#CC79A7",
  "keyence"      = "#E41A1C",
  "chem_screen"  = "#B8860B",
  "chem_screen_large" = "#533c05",
  "cellpose_sam" = "#0072B2",
  "global"       = "black",
  "uw" = "#984EA3"
)

method_label_map <- c(
  "stardist"    = "StarDist",
  "stardist_50" = "StarDist (50%)",
  "stardist_75" = "StarDist (75%)",
  "stardist_100" = "StarDist (100%)",
  "micro_sam"   = "Micro-SAM",
  "combined"  = "In-Lab",
  "chem_screen" = "In-Lab",
  "keyence"     = "In-Lab",
  "cellpose_sam"= "Cellpose SAM",
  "interhuman" = "Human\nagreement",
  "uw"      = "Cross Genotype (Alt Micrscope, Reporter)"
)

long_method_label_map <- c(
  "stardist"    = "StarDist",
  "micro_sam"   = "Micro-SAM",
  "combined"  = "Custom (Combined)",
  "chem_screen" = "In-Lab (Chem-Screen Only)",
  "keyence"     = "In-Lab (Keyence Only)",
  "cellpose_sam"= "Cellpose SAM",
  "interhuman" = "Human\nagreement",
  "uw"      = "Cross Genotype (Alt Micrscope, Reporter)"
)

short_dataset_map <- c(
  "chem_screen" = "Chem Screen",
  "keyence"     = "Keyence",
  "combined" = "Combined",
  "uw"          = "OOB: Cross Genotype"
)

inst_label_map <- c(
  "cc"    = "CC",
  "recop" = "Cellpose",
  "fps"   = "Marker\nWatershed"
)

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

## color hash for gen ds comparision
## need to add to package
load("R/stats/intermed_files/gen_ds_pal.Rda")
load("R/stats/intermed_files/gen_ds_membership.Rda")
## consistent ordering of datsets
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

source("R/local_configs.R")

source("R/figs/shared_plotting/metric_violin_plot.R")
