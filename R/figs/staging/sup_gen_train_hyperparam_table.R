# Extract manuscript-relevant generalist-model training settings.
#
# This script expects an existing tibble named
# `gen_comp_pw_full_img_training_spec` with authoritative `method`, `dataset`,
# `variant`, and `run_config_json` columns.

library(tidyverse)
library(jsonlite)
library(fs)

read_json_safe <- function(path) {
  if (
    length(path) != 1L ||
    is.na(path) ||
    !nzchar(path)
  ) {
    return(NULL)
  }

  path <- path.expand(path)

  if (!fs::file_exists(path)) {
    return(NULL)
  }

  if (file.access(path, mode = 4) != 0) {
    stop(
      "JSON file exists but is not readable:\n",
      path,
      call. = FALSE
    )
  }

  tryCatch(
    jsonlite::fromJSON(
      path,
      simplifyVector = FALSE
    ),
    error = function(e) {
      stop(
        "Unable to read JSON file:\n",
        path,
        "\nUnderlying error: ",
        conditionMessage(e),
        call. = FALSE
      )
    }
  )
}
scalar <- function(x) {
  if (is.null(x) || length(x) == 0) {
    return(NA_character_)
  }

  values <- unlist(x, recursive = TRUE, use.names = FALSE)
  if (length(values) == 0) {
    return(NA_character_)
  }

  paste(as.character(values), collapse = ";")
}

first_scalar <- function(x) {
  if (is.null(x) || length(x) == 0) {
    return(NA_character_)
  }

  values <- unlist(x, recursive = TRUE, use.names = FALSE)
  if (length(values) == 0) {
    return(NA_character_)
  }

  as.character(values[[1]])
}

get_nested <- function(x, keys) {
  cur <- x
  for (k in keys) {
    if (is.null(cur) || is.null(cur[[k]])) {
      return(NA_character_)
    }
    cur <- cur[[k]]
  }

  scalar(cur)
}

get_first_nested <- function(x, key_sets) {
  for (keys in key_sets) {
    value <- get_nested(x, keys)
    if (!is.na(value)) {
      return(value)
    }
  }

  NA_character_
}

collapse_vec <- function(x) {
  scalar(x)
}

read_run <- function(path) {
  read_json_safe(path)
}

get_output_dir <- function(run) {
  args_output_dir <- get_first_nested(
    run,
    list(
      c("args", "model_dir"),
      c("derived", "model_dir_resolved")
    )
  )

  local_name <- get_first_nested(
    run,
    list(
      c("args", "local_name"),
      c("derived", "local_name")
    )
  )

  if (!is.na(args_output_dir) && !is.na(local_name)) {
    return(file.path(args_output_dir, local_name))
  }

  args_output_dir
}

write_generalist_training_settings <- function(
    gen_comp_pw_full_img_training_spec,
    output_dir = "."
) {
  required_cols <- c("method", "dataset", "variant", "run_config_json")
  missing_cols <- setdiff(required_cols, names(gen_comp_pw_full_img_training_spec))
  if (length(missing_cols) > 0) {
    stop(
      "gen_comp_pw_full_img_training_spec is missing required column(s): ",
      paste(missing_cols, collapse = ", "),
      call. = FALSE
    )
  }

  fs::dir_create(output_dir)

  shared_generalist_training_settings <- tibble::tribble(
    ~setting, ~value,
    "Datasets", "Keyence, Opera Phenix, Combined",
    "Preprocessing variants", "full_img, cht, patchwise",
    "Model-selection metric", "tuning-set F1 at IoU >= 0.5",
    "Checkpoint selection", "highest tuning-set F1",
    "Post-processing threshold selection", "highest tuning-set F1",
    "Final evaluation", "Independent test set only",
    "Evaluation interval", "every 10 epochs where applicable",
    "Early stopping", "50 epochs without tuning-set F1 improvement where applicable",
    "Primary metric", "per-image F1 at IoU >= 0.5"
  )

  generalist_runs <- gen_comp_pw_full_img_training_spec |>
    dplyr::filter(method %in% c("cellpose_sam", "micro_sam", "stardist")) |>
    dplyr::filter(!is.na(run_config_json)) |>
    dplyr::mutate(run = purrr::map(run_config_json, read_run))

  cellpose_sam_training_settings <- generalist_runs |>
    dplyr::filter(method == "cellpose_sam") |>
    dplyr::transmute(
      method,
      dataset,
      variant,
      starting_model = purrr::map_chr(
        run,
        ~ get_first_nested(.x, list(c("args", "starting_model"), c("derived", "starting_model")))
      ),
      input_channel = purrr::map_chr(
        run,
        ~ get_first_nested(.x, list(c("args", "rgb_to_grey"), c("derived", "rgb_to_grey")))
      ),
      learning_rate = purrr::map_chr(run, ~ {
        lr <- .x$args$learning_rates
        if (is.null(lr)) {
          get_nested(.x, c("derived", "learning_rate"))
        } else {
          first_scalar(lr)
        }
      }),
      weight_decay = purrr::map_chr(run, ~ get_nested(.x, c("args", "weight_decay"))),
      batch_size = purrr::map_chr(run, ~ get_nested(.x, c("args", "batch_size"))),
      max_epochs = purrr::map_chr(run, ~ get_nested(.x, c("args", "max_epochs"))),
      epoch_interval = purrr::map_chr(run, ~ get_nested(.x, c("args", "epoch_interval"))),
      early_stop_no_improve = purrr::map_chr(run, ~ get_nested(.x, c("args", "f_one_nonimprove"))),
      crop_to_cht_bbox = purrr::map_chr(
        run,
        ~ get_first_nested(.x, list(c("args", "crop_to_cht_bbox"), c("derived", "crop_to_cht_bbox")))
      ),
      cht_bbox_halo = purrr::map_chr(
        run,
        ~ get_first_nested(.x, list(c("args", "cht_bbox_halo"), c("derived", "cht_bbox_halo")))
      ),
      geom_config_used = purrr::map_lgl(run, ~ !is.null(.x$args$geom_config)),
      flow_thresholds_tested = purrr::map_chr(run, ~ collapse_vec(.x$args$flow_thresholds)),
      cellprob_thresholds_tested = purrr::map_chr(run, ~ collapse_vec(.x$args$cellprob_thresholds)),
      selected_flow_threshold = purrr::map_chr(run, ~ get_nested(.x, c("derived", "flow_threshold"))),
      selected_cellprob_threshold = purrr::map_chr(run, ~ get_nested(.x, c("derived", "cellprob_threshold"))),
      min_size = purrr::map_chr(run, ~ get_nested(.x, c("derived", "min_size")))
    )

  micro_sam_training_settings <- generalist_runs |>
    dplyr::filter(method == "micro_sam") |>
    dplyr::transmute(
      method,
      dataset,
      variant,
      backbone = purrr::map_chr(
        run,
        ~ get_first_nested(.x, list(c("args", "model_type"), c("derived", "model_type")))
      ),
      input_channel = purrr::map_chr(
        run,
        ~ get_first_nested(.x, list(c("args", "rgb_to_grey"), c("derived", "rgb_to_grey")))
      ),
      patch_size = purrr::map_chr(run, ~ get_nested(.x, c("args", "patch_size"))),
      patch_shape = purrr::map_chr(run, ~ collapse_vec(.x$derived$patch_shape)),
      batch_size = purrr::map_chr(run, ~ get_nested(.x, c("args", "batch_size"))),
      n_objects_per_batch = purrr::map_chr(run, ~ get_nested(.x, c("args", "n_objects_per_batch"))),
      train_instance_segmentation = purrr::map_chr(
        run,
        ~ get_nested(.x, c("args", "train_instance_segmentation"))
      ),
      max_epochs = purrr::map_chr(run, ~ get_nested(.x, c("args", "max_epochs"))),
      epoch_interval = purrr::map_chr(run, ~ get_nested(.x, c("args", "epoch_interval"))),
      early_stop_no_improve = purrr::map_chr(run, ~ get_nested(.x, c("args", "f_one_nonimprove"))),
      geom_config_used = purrr::map_lgl(run, ~ !is.null(.x$args$geom_config)),
      crop_to_cht_bbox = purrr::map_chr(run, ~ get_nested(.x, c("args", "crop_to_cht_bbox"))),
      cht_bbox_halo = purrr::map_chr(run, ~ get_nested(.x, c("args", "cht_bbox_halo")))
    )

  stardist_training_settings <- generalist_runs |>
    dplyr::filter(method == "stardist") |>
    dplyr::transmute(
      method,
      dataset,
      variant,
      starting_model = purrr::map_chr(
        run,
        ~ get_first_nested(
          .x,
          list(c("args", "starting_stardist_model"), c("derived", "starting_stardist_model"))
        )
      ),
      pretrained = purrr::map_chr(run, ~ get_nested(.x, c("args", "pretrained"))),
      input_channel = purrr::map_chr(
        run,
        ~ get_first_nested(.x, list(c("args", "rgb_to_grey"), c("derived", "rgb_to_grey")))
      ),
      augmenter = purrr::map_chr(run, ~ get_nested(.x, c("args", "augmenter"))),
      wrapper_max_epochs = purrr::map_chr(run, ~ get_nested(.x, c("args", "max_epochs"))),
      wrapper_epoch_interval = purrr::map_chr(run, ~ get_nested(.x, c("args", "epoch_interval"))),
      wrapper_early_stop_no_improve = purrr::map_chr(run, ~ get_nested(.x, c("args", "f_one_nonimprove"))),
      crop_to_cht_bbox = purrr::map_chr(
        run,
        ~ get_first_nested(.x, list(c("args", "crop_to_cht_bbox"), c("derived", "crop_to_cht_bbox")))
      ),
      cht_bbox_halo = purrr::map_chr(
        run,
        ~ get_first_nested(.x, list(c("args", "cht_bbox_halo"), c("derived", "cht_bbox_halo")))
      ),
      geom_config_used = purrr::map_lgl(run, ~ !is.null(.x$args$geom_config))
    )

  stardist_config_settings <- generalist_runs |>
    dplyr::filter(method == "stardist") |>
    dplyr::mutate(
      output_dir = purrr::map_chr(run, get_output_dir),
      config_path = file.path(output_dir, "config.json"),
      config = purrr::map(config_path, read_json_safe)
    ) |>
    dplyr::transmute(
      method,
      dataset,
      variant,
      n_dim = purrr::map_chr(config, ~ get_nested(.x, c("n_dim"))),
      axes = purrr::map_chr(config, ~ get_nested(.x, c("axes"))),
      n_channel_in = purrr::map_chr(config, ~ get_nested(.x, c("n_channel_in"))),
      n_rays = purrr::map_chr(config, ~ get_nested(.x, c("n_rays"))),
      grid = purrr::map_chr(config, ~ collapse_vec(.x$grid)),
      backbone = purrr::map_chr(config, ~ get_nested(.x, c("backbone"))),
      unet_n_depth = purrr::map_chr(config, ~ get_nested(.x, c("unet_n_depth"))),
      unet_kernel_size = purrr::map_chr(config, ~ collapse_vec(.x$unet_kernel_size)),
      unet_n_filter_base = purrr::map_chr(config, ~ get_nested(.x, c("unet_n_filter_base"))),
      unet_n_conv_per_depth = purrr::map_chr(config, ~ get_nested(.x, c("unet_n_conv_per_depth"))),
      unet_pool = purrr::map_chr(config, ~ collapse_vec(.x$unet_pool)),
      unet_activation = purrr::map_chr(config, ~ get_nested(.x, c("unet_activation"))),
      unet_batch_norm = purrr::map_chr(config, ~ get_nested(.x, c("unet_batch_norm"))),
      unet_dropout = purrr::map_chr(config, ~ get_nested(.x, c("unet_dropout"))),
      net_conv_after_unet = purrr::map_chr(config, ~ get_nested(.x, c("net_conv_after_unet"))),
      train_patch_size = purrr::map_chr(config, ~ collapse_vec(.x$train_patch_size)),
      train_background_reg = purrr::map_chr(config, ~ get_nested(.x, c("train_background_reg"))),
      train_foreground_only = purrr::map_chr(config, ~ get_nested(.x, c("train_foreground_only"))),
      train_dist_loss = purrr::map_chr(config, ~ get_nested(.x, c("train_dist_loss"))),
      train_loss_weights = purrr::map_chr(config, ~ collapse_vec(.x$train_loss_weights)),
      train_class_weights = purrr::map_chr(config, ~ collapse_vec(.x$train_class_weights)),
      train_epochs = purrr::map_chr(config, ~ get_nested(.x, c("train_epochs"))),
      train_steps_per_epoch = purrr::map_chr(config, ~ get_nested(.x, c("train_steps_per_epoch"))),
      train_learning_rate = purrr::map_chr(config, ~ get_nested(.x, c("train_learning_rate"))),
      train_batch_size = purrr::map_chr(config, ~ get_nested(.x, c("train_batch_size"))),
      train_reduce_lr_factor = purrr::map_chr(config, ~ get_nested(.x, c("train_reduce_lr", "factor"))),
      train_reduce_lr_patience = purrr::map_chr(config, ~ get_nested(.x, c("train_reduce_lr", "patience"))),
      train_reduce_lr_min_delta = purrr::map_chr(config, ~ get_nested(.x, c("train_reduce_lr", "min_delta")))
    )

  stardist_threshold_settings <- generalist_runs |>
    dplyr::filter(method == "stardist") |>
    dplyr::mutate(
      output_dir = purrr::map_chr(run, get_output_dir),
      thresholds_path = file.path(output_dir, "thresholds.json"),
      thresholds = purrr::map(thresholds_path, read_json_safe)
    ) |>
    dplyr::transmute(
      method,
      dataset,
      variant,
      probability_threshold = purrr::map_chr(thresholds, ~ get_nested(.x, c("prob"))),
      nms_threshold = purrr::map_chr(thresholds, ~ get_nested(.x, c("nms"))),
      threshold_selection_metric = "tuning-set F1 at IoU >= 0.5"
    )

  outputs <- list(
    shared_generalist_training_settings = shared_generalist_training_settings,
    cellpose_sam_training_settings = cellpose_sam_training_settings,
    micro_sam_training_settings = micro_sam_training_settings,
    stardist_training_settings = stardist_training_settings,
    stardist_config_settings = stardist_config_settings,
    stardist_threshold_settings = stardist_threshold_settings
  )

  purrr::iwalk(
    outputs,
    ~ readr::write_csv(.x, fs::path(output_dir, paste0(.y, ".csv")))
  )

  invisible(outputs)
}

if (exists("gen_comp_pw_full_img_training_spec", inherits = TRUE)) {
  generalist_training_settings <- write_generalist_training_settings(
    gen_comp_pw_full_img_training_spec
  )
}

format_sci_pretty <- function(x) {
  if (is.na(x)) return(NA_character_)

  x_num <- suppressWarnings(as.numeric(x))

  if (is.na(x_num)) {
    return(as.character(x))
  }

  sci <- format(x_num, scientific = TRUE, trim = TRUE)
  parts <- strsplit(sci, "e", fixed = TRUE)[[1]]

  base <- as.numeric(parts[1])
  exponent <- as.integer(parts[2])

  superscript_map <- c(
    "0" = "⁰", "1" = "¹", "2" = "²", "3" = "³", "4" = "⁴",
    "5" = "⁵", "6" = "⁶", "7" = "⁷", "8" = "⁸", "9" = "⁹",
    "-" = "⁻", "+" = "⁺"
  )

  exponent_pretty <- paste0(
    superscript_map[strsplit(as.character(exponent), "")[[1]]],
    collapse = ""
  )

  paste0(base, "×10", exponent_pretty)
}

unique_non_na_pretty <- function(x) {
  vals <- unique(na.omit(x))

  if (length(vals) == 0) {
    return(NA_character_)
  }

  if (length(vals) > 1) {
    warning("More than one unique non-NA value found: ", paste(vals, collapse = ", "))
    return(paste(vapply(vals, format_sci_pretty, character(1)), collapse = "; "))
  }

  format_sci_pretty(vals[[1]])
}

format_range_value <- function(x) {
  vals <- sort(unique(na.omit(x)))

  if (length(vals) == 0) {
    return(NA_character_)
  }

  if (length(vals) == 1) {
    return(as.character(vals))
  }

  paste0(min(vals), "\u2013", max(vals))
}


generalist_training_settings <- write_generalist_training_settings(
  gen_comp_pw_full_img_met_df
)

gen_train_hyperparam_table_df <- tribble(
  ~Setting, ~"Cellpose-SAM", ~"microSAM", ~"StarDist",
  "Starting model", "`cpsam`", "`vit_b_lm`", "`2D_versatile_fluo`",
  "Training patch/input size", "224 × 224 (default)", "512 × 512 (default)", "256 × 256 (default)",
  "Batch size",
  format_range_value(generalist_training_settings$cellpose_sam_training_settings$batch_size),
  format_range_value(generalist_training_settings$micro_sam_training_settings$batch_size),
  "8",
  "Learning rate",
  unique_non_na_pretty(generalist_training_settings$cellpose_sam_training_settings$learning_rate),
  "1×10⁻⁵ (default)",
  "3×10⁻⁴ (default)",
  "Weight decay",
  paste(unique_non_na_pretty(generalist_training_settings$cellpose_sam_training_settings$weight_decay), "(default)"),
  "1×10⁻² (AdamW default)",
  "0 (default)"
)

gen_train_hyperparam_table <- gen_train_hyperparam_table_df |>
  gt() |>
  fmt_markdown(columns = everything()) |>
  tab_options(
    table.width = px(672),   # 7 inches at 96 dpi
    table.font.size = px(8),
    data_row.padding = px(3),
    column_labels.padding = px(4)
  )
