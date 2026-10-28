make_fig_4 <- function(source_all_figs = TRUE) {

  if (source_all_figs) {
    source("R/figs/staging/gen_ds_heatmap_sh.R", local = TRUE)
    source("R/figs/staging/f1_across_variants_upd.R", local = TRUE)
  }

  fig_4_panel <- plot_grid(
    gen_ds_heatmap_body_gg,
    f1_across_variants_upd,
    NULL,
    ncol = 1,
    rel_heights = c(2,1.5,1),
    labels = c("A", "B", "")
  )

  mysave(fig_4_panel, w = 7.5, h = 9.75)
}

make_fig_4()
