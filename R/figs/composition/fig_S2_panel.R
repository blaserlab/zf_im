## supplemental figure 2: hspc segmentation


make_sup_hspc_train <- function(source_all_figs = TRUE) {

  source(here::here("R", "helper_fxns", "stack_aligned.R"))
  if (source_all_figs) {
    source("R/figs/staging/loss_fxn_dice_comp.R", local = TRUE)
    source("R/figs/staging/inst_goal_diam_plot.R", local = TRUE)
    source("R/figs/staging/unet_latency_decomp_plot.R", local = TRUE)
  }

  w <- 7.5
  h <- 9.75
  rel_heights <- c(0.85, 1, 1, 1)
  label_y <- 1 - c(0, cumsum(rel_heights / sum(rel_heights))[1:3])

  sup_hspc_train <- stack_aligned(
    list(loss_fxn_dice_comp, inst_goal_diam_plot, unet_latency_decomp_plot),
    rel_heights = rel_heights,
    width = w,
    height = h
  ) +
    draw_plot_label(c("A", "B", "C", "D"), x = 0, y = label_y, size = 14)

  mysave(sup_hspc_train, w = w, h = h)
}
make_sup_hspc_train()
