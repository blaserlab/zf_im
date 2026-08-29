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

sup_hspc_train
