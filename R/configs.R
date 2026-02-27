
# output directories
figs_out <- "~/network/X/Labs/Blaser/staff/xavier/manuscripts/zim/figs/r_pdf"
tables_out <- "~/network/X/Labs/Blaser/staff/xavier/manuscripts/zim/figs/r_table"
# set the figure device
device <- "pdf"

# graphical parameters ####
main_fontsize = 10
theme_set(theme_cowplot(font_size = main_fontsize))
options(Biostrings.coloring = F)

# conflicts ---------------------------------------------------------------
# resolve conflicting function names here

conflict_prefer("filter", "dplyr")
conflict_prefer("lag", "dplyr")
conflict_prefer("select", "dplyr")
conflict_prefer("rename", "dplyr")
conflict_prefer("count", "dplyr")
conflict_prefer("setdiff", "base")

# analysis configurations -------------------------------------------------
# use this section to set graphical themes, color palettes, etc.

source(here::here("R", "stats", "functions", "interhuman_agree_sum.R"))

color_map <- c(
  "stardist"     = "#009E73",
  "micro_sam"    = "#56B4E9",
  "own_method"   = "#CC79A7",
  "chem_screen"  = "#B8860B",
  "keyence"      = "#E41A1C",
  "cellpose_sam" = "#0072B2",
  "global"       = "black",
  "uw" = "#984EA3"
)

method_label_map <- c(
  "stardist"    = "StarDist",
  "micro_sam"   = "Micro-SAM",
  "own_method"  = "Custom (Combined)",
  "chem_screen" = "In-Lab (Chem-Screen Only)",
  "keyence"     = "In-Lab (Keyence Only)",
  "cellpose_sam"= "Cellpose SAM",
  "uw"      = "Cross Genotype (Alt Micrscope, Reporter)"
)

short_dataset_map <- c(
  "chem_screen" = "Chem-Screen",
  "keyence"     = "Keyence",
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
  'ap'="Precision",
  'tp'="True Positive",
  'fp'="False Positive",
  'fn'="False Negative",
  'recall'="Recall",
  'f1' = "F-1 Score",
  'dc'= "DICE coefficient",
  'loss' = "Weighted Loss",
  'f1_per_img'="Mean F1 per Image"
)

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
