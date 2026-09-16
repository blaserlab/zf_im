## supplemental figure 2: hspc segmentation

make_sup_hspc_train <- function(source_all_figs = TRUE) {
  source_all_figs <- TRUE

  if (source_all_figs) {
    source("R/figs/staging/f1_across_variants_upd.R", local = TRUE)
    source("R/figs/staging/loss_fxn_dice_comp.R", local = TRUE)
    source("R/figs/staging/inst_goal_diam_plot.R", local = TRUE)
    source("R/figs/staging/sup_latency_throughput_tbl.R", local = TRUE)
    source("R/figs/staging/latency_sgl_img_f1_scatter.R", local = TRUE)
    source("R/figs/staging/unet_latency_decomp_plot.R", local = TRUE)
  }

  loss_top <- loss_fxn_dice_comp +
    theme(
      legend.position = "right",
      legend.direction = "vertical",
      legend.box = "vertical"
    )

  bottom_row <- (
    inst_goal_diam_plot |
      (
        unet_latency_decomp_plot +
          theme(axis.text.y = element_text(angle = 0))
      )
  ) +
    plot_layout(
      widths = c(1, 1),
      guides = "collect"
    ) &
    theme(
      legend.position = "bottom",
      legend.direction = "horizontal",
      legend.box = "horizontal"
    )

  sup_hspc_train <- (
    loss_top /
      bottom_row
  ) +
    plot_layout(
      heights = c(2, 2)
    )
  mysave(sup_hspc_train, w = 7, h = 5)
}
make_sup_hspc_train()
