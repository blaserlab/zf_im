loss_top <- loss_fxn_dice_comp +
  theme(
    legend.position = "right",
    legend.direction = "vertical",
    legend.box = "vertical"
  )

top_row <- (
  plot_spacer() | loss_top
) +
  plot_layout(
    widths = c(2, 5)
  )

bottom_row <- (
  inst_goal_diam_plot |
    (
      unet_latency_decomp_plot +
        theme(axis.text.y = element_text(angle = 0))
    )
) +
  plot_layout(
    widths = c(4.6666, 2.3333),
    guides = "collect"
  ) &
  theme(
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.box = "horizontal"
  )

sup_hspc_train <- (
  top_row /
    bottom_row
) +
  plot_layout(
    heights = c(2, 3)
  )

sup_hspc_train
