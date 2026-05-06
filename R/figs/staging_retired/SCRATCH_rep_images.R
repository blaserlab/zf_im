# make_figure.R
# -------------
# Generates a multi-row/column figure PDF for image analysis pipeline results.
#
# Layout
# ------
# Columns : keyence (640x48 px, 2x mag) | chem_screen (1284x128 px, 1x mag)
# Rows    : one per model x training regime, grouped by model:
#             own_method   – solo
#             own_method   – combined
#             micro_sam    – solo
#             micro_sam    – combined
#             cellpose_sam – solo
#             cellpose_sam – combined
#             stardist     – solo
#             stardist     – combined
#
# Color scheme
# ------------
# METHOD_COLOR_MAP colors are applied per-model group:
#   - solid swatch strip on the left edge of each row
#   - tinted + outlined border around each image cell
#   - dotted separator line between solo/combined within a group
#
# Sizing
# ------
# Total image area = 7.5 inches, split equally between 2 domain columns.
# Keyence upscaled 2x nearest-neighbour; chem_screen kept at 1x.
# interpolate = FALSE at both magick and grid stages.
#
# Dependencies
# ------------
# install.packages(c("magick", "grid", "grDevices"))

library(magick)
library(grid)
library(grDevices)

# =============================================================================
# 1. CONFIGURATION — swap pseudo paths for real ones
# =============================================================================

MODELS <- c("own_method", "micro_sam", "cellpose_sam", "stardist")

REGIMES <- list(
  list(key = "solo",     label = "Solo"),
  list(key = "combined", label = "Combined")
)

# Columns: image domains (left → right)
COL_DEFS <- list(
  list(key = "keyence",     label = "Keyence",     domain = "keyence"),
  list(key = "chem_screen", label = "Chem Screen", domain = "chem_screen")
)

# Native pixel dimensions
DOMAIN_SIZE <- list(
  chem_screen = c(w = 1284, h = 128),
  keyence     = c(w = 640,  h = 48)
)

# Integer nearest-neighbour magnification per domain
DOMAIN_MAGNIFY <- list(
  chem_screen = 1,
  keyence     = 2
)

# Color per model
METHOD_COLOR_MAP <- list(
  own_method    = "#4E79A7",   # steel blue
  micro_sam     = "#F28E2B",   # warm orange
  cellpose_sam  = "#59A14F",   # mid green
  stardist      = "#E15759"    # soft red
)


# Pseudo paths — named "model|regime|domain"
IMAGES <- list(
  "own_method|solo|keyence"           = "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/gen_swp/patches/keyence/stardist_75pct/stitched/runx_mcherry_inX_mtd_72hpf_06242024_red_24_overlap.png",
  "own_method|solo|chem_screen"       = "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/gen_swp/patches/combined/stardist_75pct/stitched/B5_08292025_overlap.png",
  "own_method|combined|keyence"       = "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/gen_swp/patches/keyence/stardist_75pct/stitched/runx_mcherry_inX_mtd_72hpf_06242024_red_24_overlap.png",
  "own_method|combined|chem_screen"   = "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/gen_swp/patches/combined/stardist_75pct/stitched/B5_08292025_overlap.png",

  "micro_sam|solo|keyence"            = "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/gen_swp/patches/keyence/stardist_75pct/stitched/runx_mcherry_inX_mtd_72hpf_06242024_red_24_overlap.png",
  "micro_sam|solo|chem_screen"        = "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/gen_swp/patches/combined/stardist_75pct/stitched/B5_08292025_overlap.png",
  "micro_sam|combined|keyence"        = "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/gen_swp/patches/keyence/stardist_75pct/stitched/runx_mcherry_inX_mtd_72hpf_06242024_red_24_overlap.png",
  "micro_sam|combined|chem_screen"    = "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/gen_swp/patches/combined/stardist_75pct/stitched/B5_08292025_overlap.png",

  "cellpose_sam|solo|keyence"         = "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/gen_swp/patches/keyence/stardist_75pct/stitched/runx_mcherry_inX_mtd_72hpf_06242024_red_24_overlap.png",
  "cellpose_sam|solo|chem_screen"     = "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/gen_swp/patches/combined/stardist_75pct/stitched/B5_08292025_overlap.png",
  "cellpose_sam|combined|keyence"     = "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/gen_swp/patches/keyence/stardist_75pct/stitched/runx_mcherry_inX_mtd_72hpf_06242024_red_24_overlap.png",
  "cellpose_sam|combined|chem_screen" = "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/gen_swp/patches/combined/stardist_75pct/stitched/B5_08292025_overlap.png",

  "stardist|solo|keyence"             = "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/gen_swp/patches/keyence/stardist_75pct/stitched/runx_mcherry_inX_mtd_72hpf_06242024_red_24_overlap.png",
  "stardist|solo|chem_screen"         = "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/gen_swp/patches/combined/stardist_75pct/stitched/B5_08292025_overlap.png",
  "stardist|combined|keyence"         = "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/gen_swp/patches/keyence/stardist_75pct/stitched/runx_mcherry_inX_mtd_72hpf_06242024_red_24_overlap.png",
  "stardist|combined|chem_screen"     = "~/network/X/Labs/Blaser/share/shared_projects/AI_Manuscript_Images/output/gen_swp/patches/combined/stardist_75pct/stitched/B5_08292025_overlap.png"
)

OUTPUT_PDF <- "pipeline_figure.pdf"

# =============================================================================
# 2. LAYOUT CONSTANTS (inches)
# =============================================================================

PAGE_MARGIN      <- 0.25   # all sides
ROW_LABEL_WIDTH  <- 0.75   # total left label column (swatch + model name + regime)
SWATCH_W         <- 0.07   # colored model strip width
REGIME_LABEL_W   <- 0.25   # rightmost portion of label area for Solo/Combined
TOTAL_IMG_WIDTH  <- 7.50   # total width for image columns
N_COLS           <- length(COL_DEFS)
COL_GAP          <- 0.06   # gap between the 2 domain columns
ROW_GAP          <- 0.035  # gap between rows within a model group
MODEL_GROUP_GAP  <- 0.12   # extra gap between model groups
HEADER_HEIGHT    <- 0.22   # column header bar
BORDER_PAD       <- 0.025  # padding inside colored cell border

col_width_in <- (TOTAL_IMG_WIDTH - COL_GAP * (N_COLS - 1)) / N_COLS

# =============================================================================
# 3. HELPERS
# =============================================================================

domain_dims_in <- function(domain) {
  mag   <- DOMAIN_MAGNIFY[[domain]]
  px    <- DOMAIN_SIZE[[domain]]
  scale <- col_width_in / (px["w"] * mag)
  list(w_in = col_width_in, h_in = (px["h"] * mag) * scale)
}

load_image_nearest <- function(path, domain) {
  mag <- DOMAIN_MAGNIFY[[domain]]
  px  <- DOMAIN_SIZE[[domain]]
  img <- magick::image_read(path)
  if (mag > 1) {
    img <- magick::image_resize(
      img,
      geometry = magick::geometry_size_pixels(width  = px["w"] * mag,
                                              height = px["h"] * mag),
      filter = "Point"
    )
  }
  as.raster(img)
}

make_placeholder <- function(domain) {
  mag <- DOMAIN_MAGNIFY[[domain]]
  px  <- DOMAIN_SIZE[[domain]]
  as.raster(matrix(grDevices::rgb(0.75, 0.75, 0.75),
                   nrow = px["h"] * mag, ncol = px["w"] * mag))
}

draw_cell <- function(x_left, y_bot_grid, cell_w, cell_h,
                      raster_data, col_color, missing_img) {
  # Tinted border
  grid.rect(
    x      = unit(x_left   - BORDER_PAD, "inches"),
    y      = unit(y_bot_grid - BORDER_PAD, "inches"),
    width  = unit(cell_w   + 2 * BORDER_PAD, "inches"),
    height = unit(cell_h   + 2 * BORDER_PAD, "inches"),
    hjust = 0, vjust = 0,
    gp = gpar(fill = NA,
              col  = col_color, lwd = 1.1)
  )
  # Image
  grid.raster(
    image  = raster_data,
    x      = unit(x_left,    "inches"),
    y      = unit(y_bot_grid, "inches"),
    width  = unit(cell_w,    "inches"),
    height = unit(cell_h,    "inches"),
    hjust = 0, vjust = 0,
    interpolate = FALSE
  )
  # Missing overlay
  if (missing_img) {
    grid.rect(
      x = unit(x_left, "inches"), y = unit(y_bot_grid, "inches"),
      width = unit(cell_w, "inches"), height = unit(cell_h, "inches"),
      hjust = 0, vjust = 0,
      gp = gpar(fill = NA, col = "red", lwd = 0.8, lty = "dashed")
    )
    grid.text("missing",
              x  = unit(x_left + cell_w / 2, "inches"),
              y  = unit(y_bot_grid + cell_h / 2, "inches"),
              gp = gpar(fontsize = 5, col = "red"))
  }
}

# =============================================================================
# 4. BUILD ROW MANIFEST & PAGE DIMENSIONS
# =============================================================================

rows <- list()
for (model in MODELS) {
  for (r_idx in seq_along(REGIMES)) {
    rg    <- REGIMES[[r_idx]]
    row_h <- max(sapply(COL_DEFS, function(cd) domain_dims_in(cd$domain)$h_in))
    rows  <- c(rows, list(list(
      model        = model,
      regime_key   = rg$key,
      regime_label = rg$label,
      row_h        = row_h,
      is_last      = (r_idx == length(REGIMES))
    )))
  }
}

n_rows       <- length(rows)
n_groups     <- length(MODELS)
within_gaps  <- n_rows - n_groups          # ROW_GAP instances (within groups)
between_gaps <- n_groups - 1              # MODEL_GROUP_GAP instances

total_content_h <-
  HEADER_HEIGHT +
  sum(sapply(rows, `[[`, "row_h")) +
  ROW_GAP         * within_gaps  +
  MODEL_GROUP_GAP * between_gaps

page_w <- PAGE_MARGIN * 2 + ROW_LABEL_WIDTH + TOTAL_IMG_WIDTH
page_h <- PAGE_MARGIN * 2 + total_content_h

cat(sprintf("Page: %.3f x %.3f in\n", page_w, page_h))
cat(sprintf("Column width: %.4f in each\n", col_width_in))
for (cd in COL_DEFS) {
  d <- domain_dims_in(cd$domain)
  cat(sprintf("  %-12s %.4f x %.4f in  (mag=%dx)\n",
              cd$label, d$w_in, d$h_in, DOMAIN_MAGNIFY[[cd$domain]]))
}

# =============================================================================
# 5. DRAW
# =============================================================================

pdf(OUTPUT_PDF, width = page_w, height = page_h)
grid.newpage()

# grid origin bottom-left; cursor_y = distance from page TOP
abs_y <- function(d) page_h - d

cursor_y   <- PAGE_MARGIN
prev_model <- NULL

# ── Column headers ────────────────────────────────────────────────────────────
for (col_idx in seq_along(COL_DEFS)) {
  cd     <- COL_DEFS[[col_idx]]
  x_left <- PAGE_MARGIN + ROW_LABEL_WIDTH +
    (col_idx - 1) * (col_width_in + COL_GAP)

  grid.rect(
    x = unit(x_left, "inches"),
    y = unit(abs_y(cursor_y + HEADER_HEIGHT), "inches"),
    width = unit(col_width_in, "inches"), height = unit(HEADER_HEIGHT, "inches"),
    hjust = 0, vjust = 0,
    gp = gpar(fill = "grey20", col = NA)
  )
  grid.text(
    cd$label,
    x  = unit(x_left + col_width_in / 2, "inches"),
    y  = unit(abs_y(cursor_y + HEADER_HEIGHT / 2), "inches"),
    gp = gpar(fontsize = 8, fontface = "bold", col = "white")
  )
}
cursor_y <- cursor_y + HEADER_HEIGHT + ROW_GAP

# ── Rows ──────────────────────────────────────────────────────────────────────
for (row_idx in seq_along(rows)) {
  row       <- rows[[row_idx]]
  model     <- row$model
  col_color <- METHOD_COLOR_MAP[[model]]
  row_h     <- row$row_h

  # Extra gap between model groups
  if (!is.null(prev_model) && model != prev_model) {
    cursor_y <- cursor_y + MODEL_GROUP_GAP - ROW_GAP  # already added ROW_GAP last iter
  }
  prev_model <- model

  row_top <- cursor_y   # distance from page top to top of this row

  # ── Swatch strip ───────────────────────────────────────────────────────────
  grid.rect(
    x      = unit(PAGE_MARGIN, "inches"),
    y      = unit(abs_y(row_top + row_h), "inches"),
    width  = unit(SWATCH_W, "inches"),
    height = unit(row_h, "inches"),
    hjust = 0, vjust = 0,
    gp = gpar(fill = col_color, col = NA)
  )

  # ── Model name (solo row only, rotated) ────────────────────────────────────
  if (row$regime_key == "solo") {
    # spans both solo+combined rows vertically — nudge up half a row
    grid.text(
      gsub("_", " ", model),
      x   = unit(PAGE_MARGIN + SWATCH_W +
                   (ROW_LABEL_WIDTH - SWATCH_W - REGIME_LABEL_W) / 2, "inches"),
      y   = unit(abs_y(row_top + row_h / 2), "inches"),
      rot = 90,
      gp  = gpar(fontsize = 6, fontface = "bold", col = "grey15")
    )
  }

  # ── Regime label ───────────────────────────────────────────────────────────
  grid.text(
    row$regime_label,
    x  = unit(PAGE_MARGIN + ROW_LABEL_WIDTH - REGIME_LABEL_W / 2, "inches"),
    y  = unit(abs_y(row_top + row_h / 2), "inches"),
    rot = 90,
    gp  = gpar(fontsize = 5.5, col = "grey35",
               fontface = if (row$regime_key == "combined") "italic" else "plain")
  )

  # ── Image cells ────────────────────────────────────────────────────────────
  for (col_idx in seq_along(COL_DEFS)) {
    cd     <- COL_DEFS[[col_idx]]
    dims   <- domain_dims_in(cd$domain)
    x_left <- PAGE_MARGIN + ROW_LABEL_WIDTH +
      (col_idx - 1) * (col_width_in + COL_GAP)

    # Vertically centre image within row_h
    v_offset <- (row_h - dims$h_in) / 2

    img_key <- paste(model, row$regime_key, cd$domain, sep = "|")
    path    <- IMAGES[[img_key]]

    if (!is.null(path) && file.exists(path)) {
      rdata       <- tryCatch(load_image_nearest(path, cd$domain),
                              error = function(e) {
                                warning(sprintf("Cannot load %s: %s", path, e$message))
                                make_placeholder(cd$domain)
                              })
      missing_img <- FALSE
    } else {
      rdata       <- make_placeholder(cd$domain)
      missing_img <- TRUE
    }

    draw_cell(
      x_left     = x_left,
      y_bot_grid = abs_y(row_top + v_offset + dims$h_in),
      cell_w     = dims$w_in,
      cell_h     = dims$h_in,
      raster_data = rdata,
      col_color  = col_color,
      missing_img = missing_img
    )
  }

  # Dotted separator between solo and combined within a group
  if (row$regime_key == "solo") {
    sep_y <- abs_y(row_top + row_h + ROW_GAP / 2)
    grid.lines(
      x  = unit(c(PAGE_MARGIN + SWATCH_W, page_w - PAGE_MARGIN), "inches"),
      y  = unit(rep(sep_y, 2), "inches"),
      gp = gpar(col = adjustcolor(col_color, alpha.f = 0.5), lwd = 0.5, lty = "dotted")
    )
  }

  cursor_y <- cursor_y + row_h + ROW_GAP
}

dev.off()
cat(sprintf("Saved → %s\n", OUTPUT_PDF))
