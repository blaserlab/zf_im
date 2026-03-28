source("/workspace/xavier_workspace/zf_im/R/figs/shared_plotting/metric_violin_plot.R")

## CHANGE_ME these need to be loaded in as objects and df will simply support df
## from package but right now this is not the most updated data so it is our current
## best reflection
BASE_DIR = "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/gen_swp/full_img/keyence"
sd_specs <- tibble::tribble(
  ~method,    ~dataset,    ~df,                                                                                                                         ~filter_fps,
  "stardist_50",  "keyence", file.path(BASE_DIR, "stardist_50pct","val_stardist_vers_fluo_finetune_start_2D_versatile_fluo_03232026_ap_metrics.csv"),    FALSE,
  "stardist_75",  "keyence", file.path(BASE_DIR, "stardist_75pct","val_stardist_vers_fluo_finetune_start_2D_versatile_fluo_03232026_ap_metrics.csv"),    FALSE,
  "stardist_100",  "keyence", file.path(BASE_DIR, "stardist_100pct","val_stardist_vers_fluo_finetune_start_2D_versatile_fluo_03242026_ap_metrics.csv"),    FALSE,
)

f1_sd <-  plot_from_spec(
  sd_specs,
  threshold = 0.5,
  metrics = c("f1", "ap", "recall"))

f1_comp_stardist <- f1_sd + ylab("Per-Image F1") +
  theme(strip.text.y = element_blank(),
        legend.position = "none")
