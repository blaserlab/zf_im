## supplemental figure 1: cht-preproc

make_sup_cht_train <- function(source_all_figs = TRUE) {
  source_all_figs <- TRUE

  if (source_all_figs) {
    source("R/figs/staging/own_db_hw_scatter.R", local = TRUE)
    source("R/figs/staging/cht_cutoff.R", local = TRUE)
  }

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

  mysave(sup_cht_train, w = 7.5, h = 2)
}

make_sup_cht_train()
