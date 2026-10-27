normalize_strategy_name <- function(x) {
  x_chr <- as.character(x)
  x_norm <- tolower(trimws(x_chr))
  x_norm <- gsub("[^a-z0-9]+", "_", x_norm)
  x_norm <- gsub("(^_+|_+$)", "", x_norm)

  dplyr::case_when(
    x_norm %in% c("microsam", "micro_sam") ~ "micro_sam",
    x_norm %in% c("cellposesam", "cellpose_sam", "cp_sam") ~ "cellpose_sam",
    x_norm %in% c("stardist", "star_dist") ~ "stardist",
    x_norm %in% c("own_method", "unet", "u_net", "u_net_pipeline") ~ "own_method",
    x_norm %in% c("interhuman", "inter_human") ~ "interhuman",
    TRUE ~ x_norm
  )
}

normalize_input_type <- function(x) {
  x_chr <- as.character(x)
  x_norm <- tolower(trimws(x_chr))
  x_norm <- gsub("[^a-z0-9]+", "_", x_norm)
  x_norm <- gsub("(^_+|_+$)", "", x_norm)

  dplyr::case_when(
    x_norm %in% c("full_img", "full_image") ~ "full_img",
    x_norm %in% c("cht", "cht_crop", "crop_by_cht") ~ "cht_crop",
    x_norm %in% c("patches", "patchwise", "cht_patch", "cht_patches") ~ "patchwise",
    x_norm %in% c("own_method", "unet", "u_net") ~ "patchwise",
    TRUE ~ x_norm
  )
}

build_latency_f1_workflow_data <- function(
    own_method_latency_df,
    gen_sgl_img_latency_df,
    plot_metrics_tbl,
    method_order,
    dataset_order = c("keyence", "chem_screen", "combined"),
    method_label_map,
    latency_col = "ms_per_full_img_equiv",
    summary_fun = median
) {

  input_order <- c("full_img", "cht_crop", "patchwise")

  input_label_map <- c(
    full_img = "Full-img",
    cht_crop = "CHT crop",
    patchwise = "CHT+Patch"
  )

  latency_method_label_map <- c(
    own_method = "U-Net\nPipeline",
    stardist = "StarDist",
    cellpose_sam = "Cellpose-\nSAM",
    micro_sam = "microSAM"
  )


  if (!"n_inputs" %in% names(own_method_latency_df)) {
    stop("own_method_latency_df must contain n_inputs.")
  }

  own_component_df <- own_method_latency_df |>
    dplyr::mutate(
      dataset_name = as.character(dataset_name),
      input_scope = tolower(trimws(as.character(input_scope))),
      latency_ms = suppressWarnings(as.numeric(.data[[latency_col]])),
      n_inputs = suppressWarnings(as.numeric(n_inputs))
    ) |>
    dplyr::filter(
      dataset_name %in% dataset_order,
      input_scope %in% c("cht", "prep", "hspc"),
      !is.na(latency_ms)
    ) |>
    dplyr::group_by(dataset_name, input_scope) |>
    dplyr::summarise(
      latency_ms = dplyr::if_else(
        any(!is.na(n_inputs) & n_inputs > 0),
        stats::weighted.mean(
          latency_ms,
          w = dplyr::if_else(
            is.na(n_inputs) | n_inputs <= 0,
            0,
            n_inputs
          ),
          na.rm = TRUE
        ),
        summary_fun(latency_ms, na.rm = TRUE)
      ),
      n_inputs = sum(n_inputs, na.rm = TRUE),
      .groups = "drop"
    )

  add_missing_combined_scope <- function(component_df, scope_name) {

    has_combined_scope <- nrow(
      component_df |>
        dplyr::filter(
          dataset_name == "combined",
          input_scope == scope_name
        )
    ) > 0

    if (has_combined_scope || !"combined" %in% dataset_order) {
      return(component_df)
    }

    source_df <- component_df |>
      dplyr::filter(
        dataset_name %in% c("keyence", "chem_screen"),
        input_scope == scope_name,
        !is.na(latency_ms),
        !is.na(n_inputs),
        n_inputs > 0
      )

    if (nrow(source_df) == 0) {
      stop(
        "combined/", scope_name,
        " is missing, and keyence/chem_screen source rows with n_inputs were not found."
      )
    }

    combined_scope_df <- source_df |>
      dplyr::summarise(
        dataset_name = "combined",
        input_scope = scope_name,
        latency_ms = stats::weighted.mean(
          latency_ms,
          w = n_inputs,
          na.rm = TRUE
        ),
        n_inputs = sum(n_inputs, na.rm = TRUE),
        .groups = "drop"
      )

    dplyr::bind_rows(component_df, combined_scope_df)
  }

  own_component_df <- own_component_df |>
    add_missing_combined_scope("prep") |>
    add_missing_combined_scope("cht")

  cht_latency_df <- own_component_df |>
    dplyr::filter(input_scope == "cht") |>
    dplyr::transmute(
      dataset_name,
      cht_segmentation_ms = latency_ms
    )

  prep_latency_df <- own_component_df |>
    dplyr::filter(input_scope == "prep") |>
    dplyr::transmute(
      dataset_name,
      cht_preprocessing_ms = latency_ms
    )

  hspc_latency_df <- own_component_df |>
    dplyr::filter(input_scope == "hspc") |>
    dplyr::transmute(
      dataset_name,
      own_hspc_segmentation_ms = latency_ms
    )


  gen_latency_summary_df <- gen_sgl_img_latency_df |>
    dplyr::mutate(
      dataset_name = as.character(dataset_name),
      strategy = normalize_strategy_name(strategy),
      input_type = normalize_input_type(input_scope),
      latency_ms = suppressWarnings(as.numeric(.data[[latency_col]]))
    ) |>
    dplyr::filter(
      dataset_name %in% dataset_order,
      !strategy %in% c("own_method", "interhuman"),
      input_type %in% input_order,
      !is.na(latency_ms)
    ) |>
    dplyr::group_by(dataset_name, strategy, input_type) |>
    dplyr::summarise(
      hspc_segmentation_ms = summary_fun(latency_ms, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::left_join(cht_latency_df, by = "dataset_name") |>
    dplyr::left_join(prep_latency_df, by = "dataset_name") |>
    dplyr::mutate(
      cht_segmentation_ms = dplyr::if_else(
        input_type %in% c("cht_crop", "patchwise"),
        cht_segmentation_ms,
        0
      ),
      cht_preprocessing_ms = dplyr::if_else(
        input_type == "patchwise",
        cht_preprocessing_ms,
        0
      )
    )

  own_latency_summary_df <- cht_latency_df |>
    dplyr::left_join(prep_latency_df, by = "dataset_name") |>
    dplyr::left_join(hspc_latency_df, by = "dataset_name") |>
    dplyr::transmute(
      dataset_name,
      strategy = "own_method",
      input_type = "patchwise",
      cht_segmentation_ms = cht_segmentation_ms,
      cht_preprocessing_ms = cht_preprocessing_ms,
      hspc_segmentation_ms = own_hspc_segmentation_ms
    )

  workflow_latency_df <- dplyr::bind_rows(
    own_latency_summary_df,
    gen_latency_summary_df
  ) |>
    dplyr::mutate(
      cht_segmentation_ms = tidyr::replace_na(cht_segmentation_ms, 0),
      cht_preprocessing_ms = tidyr::replace_na(cht_preprocessing_ms, 0),
      hspc_segmentation_ms = tidyr::replace_na(hspc_segmentation_ms, 0),
      workflow_latency_ms =
        cht_segmentation_ms +
        cht_preprocessing_ms +
        hspc_segmentation_ms,
      workflow_latency_s = workflow_latency_ms / 1000
    )

  method_col <- dplyr::case_when(
    "method" %in% names(plot_metrics_tbl) ~ "method",
    "strategy" %in% names(plot_metrics_tbl) ~ "strategy",
    TRUE ~ NA_character_
  )

  if (is.na(method_col)) {
    stop("plot_metrics_tbl must contain either a method column or a strategy column.")
  }

  f1_summary_df <- plot_metrics_tbl |>
    dplyr::mutate(
      dataset_name = as.character(dataset),
      plot_variant = as.character(plot_variant),
      strategy_raw = as.character(.data[[method_col]]),
      strategy = dplyr::case_when(
        plot_variant == "own_method" ~ "own_method",
        TRUE ~ normalize_strategy_name(strategy_raw)
      ),
      input_type = normalize_input_type(plot_variant),
      f1 = suppressWarnings(as.numeric(f1))
    ) |>
    dplyr::filter(
      dataset_name %in% dataset_order,
      !strategy %in% c("interhuman"),
      plot_variant != "no_scale",
      input_type %in% input_order,
      !is.na(f1)
    ) |>
    dplyr::group_by(dataset_name, strategy, input_type) |>
    dplyr::summarise(
      mean_f1 = mean(f1, na.rm = TRUE),
      median_f1 = stats::median(f1, na.rm = TRUE),
      sd_f1 = stats::sd(f1, na.rm = TRUE),
      n_f1 = dplyr::n(),
      .groups = "drop"
    )

  workflow_summary_df <- workflow_latency_df |>
    dplyr::left_join(
      f1_summary_df,
      by = c("dataset_name", "strategy", "input_type")
    ) |>
    dplyr::mutate(
      input_lab = dplyr::recode(
        input_type,
        !!!input_label_map,
        .default = input_type
      ),
      method_lab = dplyr::recode(
        strategy,
        !!!latency_method_label_map,
        !!!method_label_map,
        .default = strategy
      )
    )

  methods_present <- unique(workflow_summary_df$strategy)

  method_order_clean <- normalize_strategy_name(method_order)

  method_order_plot <- c(
    "own_method",
    setdiff(method_order_clean, c("own_method", "interhuman"))
  )

  method_order_plot <- c(
    intersect(method_order_plot, methods_present),
    setdiff(methods_present, method_order_plot)
  )

  method_x_tbl <- tibble::tibble(
    strategy = method_order_plot,
    method_index = seq_along(method_order_plot),
    method_lab_axis = dplyr::recode(
      strategy,
      !!!latency_method_label_map,
      !!!method_label_map,
      .default = strategy
    )
  )

  workflow_summary_df <- workflow_summary_df |>
    dplyr::left_join(method_x_tbl, by = "strategy") |>
    dplyr::mutate(
      dataset_name = factor(dataset_name, levels = dataset_order),
      strategy = factor(strategy, levels = method_order_plot),
      method_lab = factor(method_lab, levels = method_x_tbl$method_lab_axis),
      input_type = factor(input_type, levels = input_order),
      input_lab = factor(input_lab, levels = unname(input_label_map[input_order]))
    ) |>
    dplyr::arrange(dataset_name, strategy, input_type)

  workflow_component_df <- workflow_summary_df |>
    dplyr::select(
      dataset_name,
      strategy,
      method_lab,
      input_type,
      input_lab,
      workflow_latency_ms,
      workflow_latency_s,
      mean_f1,
      median_f1,
      sd_f1,
      n_f1,
      cht_segmentation_ms,
      cht_preprocessing_ms,
      hspc_segmentation_ms
    ) |>
    tidyr::pivot_longer(
      cols = c(
        cht_segmentation_ms,
        cht_preprocessing_ms,
        hspc_segmentation_ms
      ),
      names_to = "latency_component",
      values_to = "component_latency_ms"
    ) |>
    dplyr::mutate(
      latency_component = dplyr::recode(
        latency_component,
        cht_segmentation_ms = "CHT segmentation",
        cht_preprocessing_ms = "CHT preprocessing",
        hspc_segmentation_ms = "HSPC segmentation"
      ),
      latency_component = factor(
        latency_component,
        levels = c(
          "CHT segmentation",
          "CHT preprocessing",
          "HSPC segmentation"
        )
      ),
      component_latency_s = component_latency_ms / 1000
    ) |>
    dplyr::filter(
      !is.na(component_latency_ms),
      component_latency_ms > 0
    )

  list(
    workflow_summary_df = workflow_summary_df,
    workflow_component_df = workflow_component_df,
    f1_summary_df = f1_summary_df,
    own_component_df = own_component_df,
    method_x_tbl = method_x_tbl
  )
}

## batch_size - 16 were ran with only allowing for one root at time
own_method_latency_sgl_img <- own_method_latency_df |>
  dplyr::mutate(
    input_scope = tolower(trimws(as.character(input_scope))),
    batch_size = suppressWarnings(as.numeric(batch_size))
  ) |>
  dplyr::filter(
    (input_scope == "cht"  & batch_size == 1) |
      (input_scope == "hspc" & batch_size == 16) |
      input_scope == "prep"
  )

gen_sgl_img_latency_df <- gen_latency_throughput_dervied_obj |>
  filter(comparison_dir == "main")

latency_f1_obj <- build_latency_f1_workflow_data(
  own_method_latency_df = own_method_latency_sgl_img,
  gen_sgl_img_latency_df = gen_sgl_img_latency_df,
  plot_metrics_tbl = plot_metrics_tbl,
  method_order = method_order,
  dataset_order = c("keyence", "chem_screen", "combined"),
  method_label_map = method_label_map,
  latency_col = "ms_per_full_img_equiv",
  summary_fun = min
)

latency_f1_df <- latency_f1_obj$workflow_summary_df
latency_f1_component_df <- latency_f1_obj$workflow_component_df

latency_f1_obj <- build_latency_f1_workflow_data(
  own_method_latency_df = own_method_latency_df,
  gen_sgl_img_latency_df = gen_sgl_img_latency_df,
  plot_metrics_tbl = plot_metrics_tbl,
  method_order = method_order,
  dataset_order = c("keyence", "chem_screen", "combined"),
  method_label_map = method_label_map,
  latency_col = "ms_per_full_img_equiv",
  summary_fun = median
)

latency_f1_df <- latency_f1_obj$workflow_summary_df
latency_f1_component_df <- latency_f1_obj$workflow_component_df

make_latency_f1_scatter <- function(
    latency_f1_df,
    method_color_map,
    short_dataset_map,
    x_scale = c("linear", "log10"),
    y_limits = c(0, 1),
    point_size = 2.8,
    label_size = 2.3,
    axis_text_size = 7.5,
    legend_text_size = 7.5,
    label_points = TRUE
) {

  x_scale <- match.arg(x_scale)

  input_order <- c("full_img", "cht_crop", "patchwise")

  input_label_map <- c(
    full_img = "Full-img",
    cht_crop = "CHT crop",
    patchwise = "CHT+Patch"
  )

  input_shape_map <- c(
    full_img = 21,
    cht_crop = 24,
    patchwise = 22
  )

  latency_method_label_map <- c(
    own_method = "U-Net\nPipeline",
    stardist = "StarDist",
    cellpose_sam = "Cellpose-\nSAM",
    micro_sam = "microSAM"
  )

  normalize_color_map_names <- function(color_map) {
    if (is.null(names(color_map))) {
      stop("method_color_map must be a named vector.")
    }

    names(color_map) <- normalize_strategy_name(names(color_map))
    color_map
  }

  method_color_map_clean <- normalize_color_map_names(method_color_map)

  plot_df <- latency_f1_df |>
    dplyr::mutate(
      dataset_name = as.character(dataset_name),
      strategy = normalize_strategy_name(strategy),
      input_type = as.character(input_type),
      method_lab = dplyr::recode(
        strategy,
        !!!latency_method_label_map,
        .default = as.character(method_lab)
      ),
      input_lab = dplyr::recode(
        input_type,
        !!!input_label_map,
        .default = input_type
      )
    ) |>
    dplyr::filter(
      !is.na(workflow_latency_s),
      workflow_latency_s > 0,
      !is.na(mean_f1),
      input_type %in% input_order
    ) |>
    dplyr::mutate(
      dataset_name = factor(dataset_name, levels = dataset_order),
      input_type = factor(input_type, levels = input_order),
      input_lab = factor(
        input_lab,
        levels = unname(input_label_map[input_order])
      )
    )
  method_order_plot <- unique(plot_df$strategy)

  method_lab_map <- plot_df |>
    dplyr::distinct(strategy, method_lab) |>
    dplyr::arrange(match(strategy, method_order_plot))

  missing_method_colors <- setdiff(
    method_order_plot,
    names(method_color_map_clean)
  )

  if (length(missing_method_colors) > 0) {
    stop(
      "method_color_map is missing colors for: ",
      paste(missing_method_colors, collapse = ", ")
    )
  }

  method_color_map_plot <- method_color_map_clean[method_order_plot]

  method_label_vec <- method_lab_map$method_lab
  names(method_label_vec) <- method_lab_map$strategy

  if (x_scale == "log10") {
    x_scale_layer <- ggplot2::scale_x_log10(
      breaks = scales::breaks_log(n = 6),
      labels = scales::label_number(),
      expand = ggplot2::expansion(mult = c(0.08, 0.18))
    )
  } else {
    x_scale_layer <- ggplot2::scale_x_continuous(
      breaks = scales::breaks_pretty(n = 6),
      labels = scales::label_number(),
      expand = ggplot2::expansion(mult = c(0.04, 0.16))
    )
  }

  p <- ggplot2::ggplot(
    plot_df,
    ggplot2::aes(
      x = workflow_latency_s,
      y = mean_f1,
      fill = strategy,
      shape = input_type
    )
  ) +
    ggplot2::geom_point(
      ggplot2::aes(alpha = source_type),
      color = "black",
      size = point_size,
      stroke = 0.45
    ) +
    ggplot2::geom_point(
      data = plot_df |> dplyr::filter(source_type == "throughput"),
      color = "red",
      size = point_size,
      stroke = 0.9,
      alpha = 0.95,
      show.legend = FALSE,
      guide = "none"
    ) +
    ggplot2::scale_alpha_manual(
      values = c(
        main = 0.80,
        throughput = 0.95
      ),
      guide = "none"
    )

  if (label_points) {
    p <- p +
      ggplot2::geom_text(
        ggplot2::aes(label = method_lab),
        size = label_size,
        hjust = -0.08,
        vjust = 0.5,
        color = "grey15",
        show.legend = FALSE
      )
  }

  p +
    ggplot2::facet_grid(
      . ~ dataset_name,
      labeller = ggplot2::as_labeller(short_dataset_map)
    ) +
    x_scale_layer +
    ggplot2::scale_y_continuous(
      limits = y_limits,
      labels = scales::label_number(accuracy = 0.01),
      expand = ggplot2::expansion(mult = c(0.02, 0.06))
    ) +
    ggplot2::scale_fill_manual(
      values = method_color_map_plot,
      breaks = method_order_plot,
      labels = unname(method_label_vec[method_order_plot]),
      name = "Model",
      drop = FALSE
    ) +
    ggplot2::scale_shape_manual(
      values = input_shape_map,
      breaks = input_order,
      labels = unname(input_label_map[input_order]),
      name = "Preproc",
      drop = FALSE
    ) +
    ggplot2::labs(
      x = "Latency per full-image (s)",
      y = "F1@0.5 IoU"
    ) +
    ggplot2::guides(
      fill = ggplot2::guide_legend(
        nrow = 1,
        byrow = TRUE,
        override.aes = list(
          shape = 21,
          color = "black",
          alpha = 1,
          size = point_size
        )
      ),
      shape = ggplot2::guide_legend(
        nrow = 1,
        byrow = TRUE,
        override.aes = list(
          fill = "grey80",
          color = "black",
          alpha = 1,
          size = point_size
        )
      ),
      alpha = "none"
    ) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::theme(
      legend.position = "top",
      legend.direction = "horizontal",
      legend.title = ggplot2::element_text(
        size = legend_text_size,
        face = "bold"
      ),
      plot.margin = ggplot2::margin(
        t = 0,
        r = 22,
        b = 2,
        l = 4,
        unit = "pt"
      )
    ) +
    cowplot::panel_border(color = "grey60", size = 0.8)
}

inference_latency_img_f1_obj <- build_latency_f1_workflow_data(
  own_method_latency_df = own_method_latency_sgl_img,
  gen_sgl_img_latency_df = best_gen_sgl_img_latency_df,
  plot_metrics_tbl = plot_metrics_tbl,
  method_order = method_order,
  dataset_order = c("keyence", "chem_screen", "combined"),
  method_label_map = method_label_map,
  latency_col = "ms_per_full_img_equiv",
  summary_fun = min
)

inference_latency_img_f1_obj_sum <- inference_latency_img_f1_obj$workflow_summary_df |>
  mutate(source_type = "main")

inference_latency_f1_scatter_plot <- make_latency_f1_scatter(
  latency_f1_df = inference_latency_img_f1_obj_sum,
  method_color_map = method_color_map,
  short_dataset_map = short_dataset_map,
  x_scale = "log10",
  label_points = FALSE
)

# inference_throughput_f1_scatter_plot (below) is not consumed by any other
# staging/composition script as of this writing -- candidate for removal,
# pending confirmation it isn't needed for standalone/interactive use.
inference_throughput_sing_img_f1_obj <- build_latency_f1_workflow_data(
  own_method_latency_df = best_own_method_throughput,
  gen_sgl_img_latency_df = best_gen_throughput_df,
  plot_metrics_tbl = plot_metrics_tbl,
  method_order = method_order,
  dataset_order = c("keyence", "chem_screen", "combined"),
  method_label_map = method_label_map,
  latency_col = "ms_per_full_img_equiv",
  summary_fun = min
)

latency_f1_both_df <- dplyr::bind_rows(
  inference_latency_img_f1_obj$workflow_summary_df |>
    dplyr::mutate(source_type = "main"),
  inference_throughput_sing_img_f1_obj$workflow_summary_df |>
    dplyr::mutate(source_type = "throughput")
)

inference_throughput_f1_scatter_plot <- make_latency_f1_scatter(
  latency_f1_df = latency_f1_both_df,
  method_color_map = method_color_map,
  short_dataset_map = short_dataset_map,
  x_scale = "log10",
  label_points = FALSE
)

