source(file.path(getwd(), "R/figs/staging/generalist_inference.R"))
library(gt)

collapse_unique <- function(x, digits = 2) {
  x <- unique(x[!is.na(x)])

  if (is.numeric(x)) {
    x <- sort(unique(round(x, digits)))
    x <- sprintf(paste0("%.", digits, "f"), x)
  } else {
    x <- sort(as.character(x))
  }

  paste(x, collapse = ", ")
}

stardist_tested_values <- stardist_summary |>
  dplyr::filter(dataset %in% names(inf_dataset_map)) |>
  dplyr::mutate(
    dataset = factor(dataset, levels = names(inf_dataset_map))
  ) |>
  dplyr::group_by(dataset) |>
  dplyr::summarise(
    pretrained_model = collapse_unique(pretrained_model),
    rel_scale = collapse_unique(rel_scale),
    effective_scale = collapse_unique(effective_scale),
    normalize_low = collapse_unique(normalize_low),
    normalize_high = collapse_unique(normalize_high),
    nms_thresh = collapse_unique(nms_thresh),
    prob_thresh = collapse_unique(prob_thresh),
    n_param_combos = dplyr::n(),
    .groups = "drop"
  ) |>
  dplyr::mutate(
    model = "StarDist",
    dataset = inf_dataset_map[as.character(dataset)]
  ) |>
  dplyr::select(model, dataset, dplyr::everything())

cellpose_tested_values <- cellpose_sam_summary |>
  dplyr::filter(dataset %in% names(inf_dataset_map)) |>
  dplyr::mutate(
    dataset = factor(dataset, levels = names(inf_dataset_map))
  ) |>
  dplyr::group_by(dataset) |>
  dplyr::summarise(
    diameter = collapse_unique(diameter),
    rel_scale = collapse_unique(rel_scale),
    flow_threshold = collapse_unique(flow_threshold),
    cellprob_threshold = collapse_unique(cellprob_threshold),
    niter = collapse_unique(niter),
    n_param_combos = dplyr::n(),
    .groups = "drop"
  ) |>
  dplyr::mutate(
    model = "Cellpose-SAM",
    dataset = inf_dataset_map[as.character(dataset)]
  ) |>
  dplyr::select(model, dataset, dplyr::everything())

stardist_tested_values_clean <- stardist_tested_values |>
  dplyr::rename(
    Model = model,
    Dataset = dataset,
    `Pretrained weights` = pretrained_model,
    `Relative rescaling factors` = rel_scale,
    `Effective scaling factors` = effective_scale,
    `Lower normalization percentile` = normalize_low,
    `Upper normalization percentile` = normalize_high,
    `Non-maximum suppression thresholds` = nms_thresh,
    `Object probability thresholds` = prob_thresh,
    `Tested parameter combinations` = n_param_combos
  )

cellpose_tested_values_clean <- cellpose_tested_values |>
  dplyr::rename(
    Model = model,
    Dataset = dataset,
    `Relative rescaling factors` = rel_scale,
    `Estimated object diameters` = diameter,
    `Flow thresholds` = flow_threshold,
    `Cell probability thresholds` = cellprob_threshold,
    `# of iterations (niter)` = niter,
    `Tested parameter combinations` = n_param_combos
  )

microsam_tested_values <- ms_summary |>
  dplyr::filter(dataset %in% names(inf_dataset_map)) |>
  dplyr::mutate(
    dataset = factor(dataset, levels = names(inf_dataset_map))
  ) |>
  dplyr::group_by(dataset) |>
  dplyr::summarise(
    rel_scale = collapse_unique(rel_scale),
    tile_shape = collapse_unique(tile_shape),
    halo = collapse_unique(halo),
    mode = collapse_unique(mode),
    center_distance_threshold = collapse_unique(center_distance_threshold),
    boundary_distance_threshold = collapse_unique(boundary_distance_threshold),
    foreground_threshold = collapse_unique(foreground_threshold),
    distance_smoothing = collapse_unique(distance_smoothing),
    foreground_smoothing = collapse_unique(foreground_smoothing),
    n_param_combos = dplyr::n(),
    .groups = "drop"
  ) |>
  dplyr::mutate(
    model = "Micro-SAM",
    dataset = inf_dataset_map[as.character(dataset)]
  ) |>
  dplyr::select(model, dataset, dplyr::everything())

microsam_tested_values_clean <- microsam_tested_values |>
  dplyr::rename(
    Model = model,
    Dataset = dataset,
    `Relative rescaling factors` = rel_scale,
    `Tile shape` = tile_shape,
    `Halo` = halo,
    `Segmentation mode` = mode,
    `Center distance thresholds` = center_distance_threshold,
    `Boundary distance thresholds` = boundary_distance_threshold,
    `Foreground thresholds` = foreground_threshold,
    `Distance smoothing values` = distance_smoothing,
    `Foreground smoothing values` = foreground_smoothing,
    `Tested parameter combinations` = n_param_combos
  )

microsam_param_gt <- microsam_tested_values_clean |>
  gt() |>
  tab_header(
    title = "Micro-SAM inference tested parameter values"
  ) |>
  cols_align(
    align = "left",
    columns = everything()
  ) |>
  tab_options(
    table.font.size = px(11),
    data_row.padding = px(4),
    column_labels.font.weight = "bold",
    table.width = pct(100)
  )

stardist_param_gt <- stardist_tested_values_clean |>
  gt() |>
  tab_header(
    title = "StarDist inference tested parameter values"
  ) |>
  cols_align(
    align = "left",
    columns = everything()
  ) |>
  tab_options(
    table.font.size = px(11),
    data_row.padding = px(4),
    column_labels.font.weight = "bold",
    table.width = pct(100)
  )

cellpose_param_gt <- cellpose_tested_values_clean |>
  gt() |>
  tab_header(
    title = "Cellpose-SAM inference tested parameter values"
  ) |>
  cols_align(
    align = "left",
    columns = everything()
  ) |>
  tab_options(
    table.font.size = px(11),
    data_row.padding = px(4),
    column_labels.font.weight = "bold",
    table.width = pct(100)
  )
