
mysave <- function(x,
                   w = 7.5,
                   h = 10.5,
                   out_path = figs_out) {
  obj_name <- deparse(substitute(x))
  ggsave(
    filename = fs::path(out_path, obj_name, ext = "pdf"),
    plot = x,
    width = w,
    height = h,
    device = cairo_pdf
  )
}
