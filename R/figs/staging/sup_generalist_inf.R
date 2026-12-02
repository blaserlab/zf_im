main <- function() {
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

  collapse_unique_with_best <- function(x, best_x, digits = 2) {
    x <- unique(x[!is.na(x)])
    best_x <- unique(best_x[!is.na(best_x)])

    if (is.numeric(x)) {
      x <- sort(unique(round(x, digits)))
      best_x <- unique(round(best_x, digits))
      x_labels <- sprintf(paste0("%.", digits, "f"), x)
      best_labels <- sprintf(paste0("%.", digits, "f"), best_x)
    } else {
      x <- sort(as.character(x))
      best_x <- as.character(best_x)
      x_labels <- x
      best_labels <- best_x
    }

    x_labels <- dplyr::if_else(
      x_labels %in% best_labels,
      paste0("**", x_labels, "**"),
      x_labels
    )

    paste(x_labels, collapse = ", ")
  }

  summarise_tested_values <- function(summary_df, best_run, param_cols, dataset_map) {
    summary_df |>
      dplyr::filter(dataset %in% names(dataset_map)) |>
      dplyr::mutate(
        dataset = factor(dataset, levels = names(dataset_map))
      ) |>
      dplyr::group_by(dataset) |>
      dplyr::group_modify(function(.x, .y) {
        dataset_best_run <- best_run |>
          dplyr::filter(dataset == .y$dataset)

        param_values <- purrr::map_dfc(param_cols, function(param_col) {
          tibble::tibble(
            !!param_col := collapse_unique_with_best(
              .x[[param_col]],
              dataset_best_run[[param_col]]
            )
          )
        })

        dplyr::bind_cols(
          param_values,
          tibble::tibble(n_param_combos = nrow(.x))
        )
      }) |>
      dplyr::ungroup() |>
      dplyr::mutate(
        dataset = dataset_map[as.character(dataset)]
      )
  }

  stardist_tested_values <- summarise_tested_values(
    summary_df = stardist_summary,
    best_run = stardist_inf_best ,
    param_cols = c(
      "pretrained_model",
      "rel_scale",
      "effective_scale",
      "normalize_low",
      "normalize_high",
      "nms_thresh",
      "prob_thresh"
    ),
    dataset_map = inf_dataset_map
  ) |>
    dplyr::mutate(model = "StarDist") |>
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

  cellpose_tested_values <- summarise_tested_values(
    summary_df = cellpose_sam_summary,
    best_run = cellpose_sam_res$best_run,
    param_cols = c(
      "diameter",
      "rel_scale",
      "flow_threshold",
      "cellprob_threshold",
      "niter"
    ),
    dataset_map = inf_dataset_map
  ) |>
    dplyr::mutate(model = "Cellpose-SAM") |>
    dplyr::select(model, dataset, dplyr::everything())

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

  microsam_tested_values <- summarise_tested_values(
    summary_df = ms_summary,
    best_run = ms_sam_res$best_run,
    param_cols = c(
      "rel_scale",
      "tile_shape",
      "halo",
      "mode",
      "center_distance_threshold",
      "boundary_distance_threshold",
      "foreground_threshold",
      "distance_smoothing",
      "foreground_smoothing"
    ),
    dataset_map = inf_dataset_map
  ) |>
    dplyr::mutate(model = "microSAM") |>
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
    gt::gt() |>
    gt::fmt_markdown(columns = -c(Model, Dataset, `Tested parameter combinations`)) |>
    gt::tab_options(
      table.font.size = gt::px(11),
      data_row.padding = gt::px(4),
      column_labels.font.weight = "bold",
      table.width = gt::pct(100)
    )

  stardist_param_gt <- stardist_tested_values_clean |>
    gt::gt() |>
    gt::fmt_markdown(columns = -c(Model, Dataset, `Tested parameter combinations`)) |>
    gt::tab_options(
      table.font.size = gt::px(11),
      data_row.padding = gt::px(4),
      column_labels.font.weight = "bold",
      table.width = gt::pct(100)
    )

  cellpose_param_gt <- cellpose_tested_values_clean |>
    gt::gt() |>
    gt::fmt_markdown(columns = -c(Model, Dataset, `Tested parameter combinations`)) |>
    gt::tab_options(
      column_labels.font.weight = "bold",
      table.width = gt::pct(100)
    )

  return(list(
    stardist_param_gt = stardist_param_gt,
    cellpose_param_gt = cellpose_param_gt,
    microsam_param_gt = microsam_param_gt
  ))
}

list2env(main(), environment())

rm(main)
