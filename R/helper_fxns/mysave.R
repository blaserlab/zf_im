source(here::here("R", "helper_fxns", "deliver_file.R"))

# Render to a temp file, then deliver to `out_path` (local dir or rclone remote)
mysave <- function(x,
                   w = 7.5,
                   h = 10.5,
                   out_path = figs_out) {
  obj_name <- deparse(substitute(x))
  local_file <- fs::path(tempdir(), obj_name, ext = "pdf")
  ggsave(
    filename = local_file,
    plot = x,
    width = w,
    height = h,
    device = cairo_pdf
  )
  deliver_file(local_file, out_path)
}
