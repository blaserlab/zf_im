main <- function() {
  # ---------------- helpers ----------------
  add_missing_cols <- function(df, cols) {
    missing <- setdiff(cols, names(df))
    for (m in missing) df[[m]] <- NA
    df
  }

  first_non_missing <- function(x) {
    x <- x[!is.na(x) & x != "" & x != "NA"]
    if (length(x) == 0) NA_character_ else as.character(x[[1]])
  }

  num_first_non_missing <- function(x) {
    x <- suppressWarnings(as.numeric(x))
    x <- x[!is.na(x)]
    if (length(x) == 0) NA_real_ else x[[1]]
  }

  mean_or_na <- function(x) {
    x <- suppressWarnings(as.numeric(x))
    if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
  }

  max_or_na <- function(x) {
    x <- suppressWarnings(as.numeric(x))
    if (all(is.na(x))) NA_real_ else max(x, na.rm = TRUE)
  }

  sum_or_na <- function(x) {
    x <- suppressWarnings(as.numeric(x))
    if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
  }

  sum_product_or_na <- function(x, y) {
    x <- suppressWarnings(as.numeric(x))
    y <- suppressWarnings(as.numeric(y))

    keep <- !is.na(x) & !is.na(y)

    if (!any(keep)) {
      NA_real_
    } else {
      sum(x[keep] * y[keep], na.rm = TRUE)
    }
  }

  pretty_method <- function(x) {
    x0 <- as.character(x)
    x1 <- x0 |>
      str_squish() |>
      str_to_lower() |>
      str_replace_all("-", "_")

    case_when(
      is.na(x0) | x0 == "" | x1 == "na" ~ NA_character_,

      x1 %in% c("own_method", "own", "u_net", "unet", "unet_hspc", "u_net_hspc") ~
        "CHT-aware U-Net",

      x1 %in% c("cellpose_sam", "cellposesam", "cellpose", "cp_sam", "cpsam") ~
        "Cellpose-SAM",

      x1 %in% c("micro_sam", "microsam", "micro_sam_env", "msam") ~
        "microSAM",

      x1 %in% c("stardist", "sdst", "sdist") ~
        "StarDist",

      TRUE ~ tools::toTitleCase(gsub("_|-", " ", x0))
    )
  }

  pretty_dataset <- function(x) {
    x0 <- as.character(x)

    case_when(
      is.na(x0) | x0 == "" | x0 == "NA" ~ NA_character_,
      str_detect(x0, regex("keyence", ignore_case = TRUE)) ~ "Keyence",
      str_detect(x0, regex("chem", ignore_case = TRUE)) ~ "Opera Phenix",
      str_detect(x0, regex("combined", ignore_case = TRUE)) ~ "Combined",
      TRUE ~ tools::toTitleCase(gsub("_|-", " ", x0))
    )
  }

  pretty_input_scope <- function(x) {
    x0 <- as.character(x)

    case_when(
      is.na(x0) | x0 == "" | x0 == "NA" ~ NA_character_,
      str_detect(x0, regex("patch|patchwise", ignore_case = TRUE)) ~ "CHT + patch",
      str_detect(x0, regex("^cht$|cht_crop|crop_by_cht", ignore_case = TRUE)) ~ "CHT crop",
      str_detect(x0, regex("full", ignore_case = TRUE)) ~ "Full image",
      str_detect(x0, regex("large", ignore_case = TRUE)) ~ "Large full image",
      str_detect(x0, regex("cht_seg", ignore_case = TRUE)) ~ "CHT localization",
      TRUE ~ tools::toTitleCase(gsub("_|-", " ", x0))
    )
  }

  pretty_gpu_class <- function(x) {
    x0 <- as.character(x)

    case_when(
      is.na(x0) | x0 == "" | x0 == "NA" ~ NA_character_,
      str_detect(x0, regex("blackwell", ignore_case = TRUE)) ~ "Blackwell",
      str_detect(x0, regex("rtx", ignore_case = TRUE)) ~ "RTX",
      TRUE ~ "Other"
    )
  }

  pretty_cht_group_header <- function(dataset_chr, variant_key) {
    dataset_chr <- as.character(dataset_chr)
    variant_key <- as.character(variant_key)

    case_when(
      dataset_chr == "Keyence" ~
        "Keyence",

      dataset_chr == "Opera Phenix" &
        str_detect(variant_key, regex("^cht_seg$", ignore_case = TRUE)) ~
        "Opera Phenix - below cutoff",

      dataset_chr == "Opera Phenix" &
        str_detect(variant_key, regex("cht_seg_large|large", ignore_case = TRUE)) ~
        "Opera Phenix - above cutoff (oversized)",

      TRUE ~ paste(dataset_chr, variant_key, sep = " - ")
    )
  }

  pretty_cht_input_scope <- function(variant_key) {
    variant_key <- as.character(variant_key)

    case_when(
      str_detect(variant_key, regex("cht_seg_large|large", ignore_case = TRUE)) ~
        "Large-image CHT localization",
      TRUE ~
        "CHT localization"
    )
  }

  # ---------------- numeric summary ----------------
  build_training_compute_summary <- function(
      gen_comp_pw_full_img_rt_df,
      own_hspc_runtime_all,
      cht_seg_training_rt_df = NULL,
      best_json_path_per_dataset = NULL
  ) {

    needed_cols <- c(
      "epoch",
      "epoch_seconds",
      "gpu_vram_peak_gb",
      "cpu_ram_peak_gb",
      "run_name",
      "method",
      "strategy",
      "dataset",
      "dataset_name",
      "dataset_source",
      "variant",
      "input_scope",
      "patch_size",
      "final_hw",
      "train_dim",
      "input_size",
      "upscale_factor",
      "batch_size",
      "trainable_parameters",
      "gpu_type",
      "epochs_ran",
      "epoch_of_best",
      "total_wall_clock_seconds",
      "seconds_to_best",
      "peak_gpu_vram_gb",
      "peak_cpu_ram_gb",
      "preprocess_seconds",
      "disk_burden_gb",
      "training_summary_json_path",
      "train_sum_json",
      "best_json_path"
    )

    gen_tbl <- gen_comp_pw_full_img_rt_df |>
      add_missing_cols(needed_cols) |>
      mutate(source_object = "generalist")

    own_tbl <- own_hspc_runtime_all |>
      add_missing_cols(needed_cols) |>
      mutate(
        source_object = "own_hspc",
        method = "own_method",
        variant = "patchwise",
        input_scope = "patchwise"
      )

    if (!is.null(best_json_path_per_dataset)) {
      own_tbl <- own_tbl |>
        filter(best_json_path %in% best_json_path_per_dataset)
    }

    if (!is.null(cht_seg_training_rt_df)) {
      cht_tbl <- cht_seg_training_rt_df |>
        add_missing_cols(needed_cols) |>
        mutate(
          source_object = "cht_seg",
          method = "unet",
          strategy = "unet",
          input_scope = variant,

          upscale_factor = case_when(
            dataset == "keyence" ~ 1,
            dataset == "chem_screen" & variant == "cht_seg" ~ 0.5,
            dataset == "chem_screen" & variant == "cht_seg_large" ~ 1024 / 2998,
            TRUE ~ 1
          )
        )
    } else {
      cht_tbl <- NULL
    }


    source_tbl <- bind_rows(gen_tbl, own_tbl, cht_tbl) |>
      mutate(
        method_key = coalesce(
          as.character(method),
          as.character(strategy)
        ),
        dataset_key = coalesce(
          as.character(dataset),
          as.character(dataset_name),
          as.character(dataset_source)
        ),
        variant_key = coalesce(
          as.character(variant),
          as.character(input_scope)
        ),
        run_id = coalesce(
          as.character(run_name),
          as.character(training_summary_json_path),
          as.character(train_sum_json),
          "unknown_run"
        ),
        patch_size_or_input_dim = coalesce(
          as.character(input_size),
          as.character(patch_size),
          as.character(final_hw),
          as.character(train_dim)
        )
      )

    # First summarize each actual training run.
    run_level_tbl <- source_tbl |>
      group_by(
        source_object,
        method_key,
        dataset_key,
        variant_key,
        run_id
      ) |>
      summarise(
        method_chr = pretty_method(first_non_missing(method_key)),
        dataset_chr = pretty_dataset(first_non_missing(dataset_key)),
        input_scope_chr = pretty_input_scope(first_non_missing(variant_key)),

        patch_size_or_input_dim = first_non_missing(patch_size_or_input_dim),
        upscale_factor = num_first_non_missing(upscale_factor),
        batch_size = num_first_non_missing(batch_size),

        trainable_parameters = mean_or_na(trainable_parameters),

        gpu_type = first_non_missing(gpu_type),
        gpu_class = pretty_gpu_class(first_non_missing(gpu_type)),

        epochs_ran = max_or_na(epoch),
        epoch_of_best = num_first_non_missing(epoch_of_best),

        total_epoch_seconds = sum_or_na(epoch_seconds),

        total_wall_clock_seconds_source =
          num_first_non_missing(total_wall_clock_seconds),

        seconds_to_best_source =
          num_first_non_missing(seconds_to_best),

        seconds_to_best_epoch_calc = {
          epoch_num <- suppressWarnings(as.numeric(epoch))
          epoch_sec <- suppressWarnings(as.numeric(epoch_seconds))
          best_epoch <- num_first_non_missing(epoch_of_best)

          if (is.na(best_epoch) || all(is.na(epoch_num)) || all(is.na(epoch_sec))) {
            NA_real_
          } else {
            sum(epoch_sec[!is.na(epoch_num) & epoch_num <= best_epoch], na.rm = TRUE)
          }
        },

        gpu_gb_seconds = sum_product_or_na(
          gpu_vram_peak_gb,
          epoch_seconds
        ),

        mean_gpu_vram_gb_weighted =
          gpu_gb_seconds / total_epoch_seconds,

        peak_gpu_vram_gb = max_or_na(c(
          peak_gpu_vram_gb,
          gpu_vram_peak_gb
        )),

        peak_cpu_ram_gb = max_or_na(c(
          peak_cpu_ram_gb,
          cpu_ram_peak_gb
        )),

        preprocess_seconds = num_first_non_missing(preprocess_seconds),
        disk_burden_gb = num_first_non_missing(disk_burden_gb),

        .groups = "drop"
      ) |>
      mutate(
        method_chr = case_when(
          source_object == "own_hspc" ~ "CHT-aware U-Net",
          source_object == "cht_seg" ~ "CHT localization U-Net",
          TRUE ~ method_chr
        ),

        input_scope_chr = case_when(
          source_object == "own_hspc" ~ "CHT + patch",
          source_object == "cht_seg" ~ pretty_cht_input_scope(variant_key),
          TRUE ~ input_scope_chr
        ),

        group_header = case_when(
          source_object == "cht_seg" ~
            pretty_cht_group_header(dataset_chr, variant_key),
          TRUE ~
            paste0(dataset_chr, " — ", method_chr)
        ),

        training_wall_seconds = coalesce(
          total_epoch_seconds,
          total_wall_clock_seconds_source
        ),

        seconds_to_best = coalesce(
          seconds_to_best_source,
          seconds_to_best_epoch_calc
        ),

        training_gpu_gb_hours = coalesce(
          gpu_gb_seconds / 3600,
          peak_gpu_vram_gb * training_wall_seconds / 3600
        ),

        wall_time_hours = training_wall_seconds / 3600,
        time_to_best_hours = seconds_to_best / 3600
      )

    bad_rows <- run_level_tbl |>
      filter(
        is.na(method_chr) |
          is.na(dataset_chr) |
          is.na(input_scope_chr) |
          is.na(group_header)
      )

    if (nrow(bad_rows) > 0) {
      print(
        bad_rows |>
          select(
            source_object,
            method_key,
            dataset_key,
            variant_key,
            run_id,
            method_chr,
            dataset_chr,
            input_scope_chr,
            group_header
          ),
        n = Inf
      )
      stop("Some rows could not be assigned method/dataset/input labels.")
    }

    # For duplicate rows, keep the lowest integrated GPU-GB-hour run.
    component_tbl <- run_level_tbl |>
      group_by(
        source_object,
        dataset_chr,
        method_chr,
        input_scope_chr,
        group_header
      ) |>
      arrange(training_gpu_gb_hours, .by_group = TRUE) |>
      slice(1) |>
      ungroup() |>
      mutate(
        # Do not report preprocessing time for Cellpose-SAM
        preprocess_seconds = if_else(
          method_chr == "Cellpose-SAM",
          NA_real_,
          preprocess_seconds
        )
      ) |>
      mutate(
        source_order = case_when(
          source_object == "cht_seg" ~ 1L,
          source_object == "own_hspc" ~ 2L,
          source_object == "generalist" ~ 3L,
          TRUE ~ 9L
        ),
        dataset_order = case_when(
          dataset_chr == "Keyence" ~ 1L,
          dataset_chr == "Opera Phenix" ~ 2L,
          dataset_chr == "Combined" ~ 3L,
          TRUE ~ 9L
        ),
        cht_order = case_when(
          group_header == "Keyence" ~ 1L,
          group_header == "Opera Phenix - below cutoff" ~ 2L,
          group_header == "Opera Phenix - above cutoff (oversized)" ~ 3L,
          TRUE ~ 9L
        ),
        method_order = case_when(
          method_chr == "CHT-aware U-Net" ~ 1L,
          method_chr == "StarDist" ~ 2L,
          method_chr == "Cellpose-SAM" ~ 3L,
          method_chr == "microSAM" ~ 4L,
          TRUE ~ 9L
        ),
        input_order = case_when(
          input_scope_chr == "Full image" ~ 1L,
          input_scope_chr == "CHT crop" ~ 2L,
          input_scope_chr == "CHT + patch" ~ 3L,
          input_scope_chr == "CHT localization" ~ 4L,
          input_scope_chr == "Large-image CHT localization" ~ 5L,
          TRUE ~ 9L
        )
      ) |>
      arrange(
        source_order,
        cht_order,
        dataset_order,
        method_order,
        input_order
      )

    component_tbl
  }

  # ---------------- GT table ----------------

  build_training_compute_table_data <- function(summary_tbl) {
    summary_tbl |>
      mutate(
        row_stub = input_scope_chr
      ) |>
      select(
        group_header,
        row_stub,
        patch_size_or_input_dim,
        upscale_factor,
        batch_size,
        trainable_parameters,
        epochs_ran,
        epoch_of_best,
        wall_time_hours,
        time_to_best_hours,
        mean_gpu_vram_gb_weighted,
        peak_gpu_vram_gb,
        peak_cpu_ram_gb,
        training_gpu_gb_hours,
        preprocess_seconds,
        disk_burden_gb,
        gpu_class
      )
  }

  build_training_compute_gt <- function(summary_tbl) {

    display_tbl <- build_training_compute_table_data(summary_tbl)

    display_tbl |>
      gt::gt(
        groupname_col = "group_header",
        rowname_col = "row_stub"
      ) |>
      gt::tab_stubhead(label = "Component/input") |>
      gt::cols_label(
        patch_size_or_input_dim = "Input size",
        upscale_factor = "Scale",
        batch_size = "Batch",
        trainable_parameters = "Parameters",
        epochs_ran = "Epochs",
        epoch_of_best = "Best epoch",
        wall_time_hours = "Training time (h)",
        time_to_best_hours = "Time to best (h)",
        mean_gpu_vram_gb_weighted = "Mean GPU VRAM (GB)",
        peak_gpu_vram_gb = "Peak GPU VRAM (GB)",
        peak_cpu_ram_gb = "Peak CPU RAM (GB)",
        training_gpu_gb_hours = "GPU-GB-h",
        preprocess_seconds = "Preprocess (s)",
        disk_burden_gb = "Disk (GB)",
        gpu_class = "GPU class"
      ) |>
      gt::tab_spanner(
        label = "Model/input",
        columns = c(
          patch_size_or_input_dim,
          upscale_factor,
          batch_size,
          trainable_parameters
        )
      ) |>
      gt::tab_spanner(
        label = "Training duration",
        columns = c(
          epochs_ran,
          epoch_of_best,
          wall_time_hours,
          time_to_best_hours
        )
      ) |>
      gt::tab_spanner(
        label = "Resource use",
        columns = c(
          mean_gpu_vram_gb_weighted,
          peak_gpu_vram_gb,
          peak_cpu_ram_gb,
          training_gpu_gb_hours,
          preprocess_seconds,
          disk_burden_gb,
          gpu_class
        )
      ) |>
      gt::fmt_number(
        columns = c(
          batch_size,
          epochs_ran,
          epoch_of_best
        ),
        decimals = 0
      ) |>
      gt::fmt_number(
        columns = c(
          upscale_factor,
          wall_time_hours,
          time_to_best_hours,
          mean_gpu_vram_gb_weighted,
          peak_gpu_vram_gb,
          peak_cpu_ram_gb,
          training_gpu_gb_hours,
          preprocess_seconds,
          disk_burden_gb
        ),
        decimals = 2
      ) |>
      gt::fmt_number(
        columns = trainable_parameters,
        decimals = 0,
        use_seps = TRUE
      ) |>
      gt::sub_missing(
        columns = everything(),
        missing_text = "—"
      )
    }

  # ---------------- run ----------------
  runtime_component_summary_numeric <- build_training_compute_summary(
    gen_comp_pw_full_img_rt_df = gen_comp_pw_full_img_rt_df,
    own_hspc_runtime_all = own_hspc_runtime_all,
    cht_seg_training_rt_df = cht_seg_training_rt_df,
    best_json_path_per_dataset = best_json_path_per_dataset
  ) |> ## remove interhuman
    dplyr::filter(
      !stringr::str_detect(
        stringr::str_to_lower(method_chr),
        "^inter[ _-]?human$"
      )
    )
  runtime_component_summary_table_df <- build_training_compute_table_data(
    runtime_component_summary_numeric
  )

  runtime_component_summary_numeric |>
    count(source_object, group_header, input_scope_chr) |>
    print(n = Inf)

  runtime_component_summary_gt <- build_training_compute_gt(
    runtime_component_summary_numeric
  )

  return(runtime_component_summary_gt)
}

runtime_component_summary_gt <- main()
runtime_component_summary_gt

rm(main)
