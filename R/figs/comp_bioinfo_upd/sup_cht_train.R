sup_cht_train <- (
  own_db_hw_scatter | cht_cutoff
) +
  plot_layout(
    widths = c(1, 2),
    guides = "collect"
  ) &
  theme(
    legend.position = "left"
  )
