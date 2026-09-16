make_fig_4 <- function(source_all_figs = TRUE) {
  source_all_figs <- TRUE

  if (source_all_figs) {
    source("R/figs/staging/gen_ds_heatmap_alt.R", local = TRUE)
    source("R/figs/staging/f1_across_variants_upd.R", local = TRUE)
  }

  fig_4_panel <- patchwork::wrap_plots(
    patchwork::wrap_elements(gen_ds_heatmap_body_gg),
    f1_across_variants_upd,
    ncol = 1,
    heights = c(3, 2.5)
  )

  mysave(fig_4_panel, w = 7, h = 6)
}

make_fig_4()
