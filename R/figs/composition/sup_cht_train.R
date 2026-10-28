## supplemental figure 1: cht-preproc

make_sup_cht_train <- function(source_all_figs = TRUE) {

  if (source_all_figs) {
    source("R/figs/staging/own_db_hw_scatter.R", local = TRUE)
    source("R/figs/staging/cht_cutoff.R", local = TRUE)
  }

  sup_cht_train <- plot_grid(
    own_db_hw_scatter,
    NULL,
    cht_cutoff,
    NULL,
    NULL,
    NULL,
    align = "v",
    axis = "h",
    ncol = 2,
    labels = c("A", "", "B", "", "", ""),
    rel_widths = c(2, 1)
  )

  mysave(sup_cht_train, w = 7.5, h = 9.75)
}

make_sup_cht_train()
