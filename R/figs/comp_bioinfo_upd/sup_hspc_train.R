sup_hspc_train <- (
  loss_fxn_dice_comp | inst_goal_diam_plot
) +
  plot_layout(
    widths = c(2, 1),
    guides = "collect"
  ) &
  theme(
    legend.position = "bottom",
    legend.text = ggtext::element_markdown(
      size = 6,
      lineheight = 0.9,
      hjust = 0
    ),
    legend.title = element_text(
      size = 6,
      face = "bold",
      hjust = 0
    ),
    legend.justification = "left",
    legend.box.just = "left"
  )
