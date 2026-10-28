
main <- function() {
  validate_unet_training_metadata <- function(x) {
    required_columns <- c(
      "dataset",
      "model_key",
      "train_dim",
      "starting_model",
      "pos_weight",
      "aug_type",
      "batch_size",
      "learning_rate",
      "number_non_improve"
    )

    missing_columns <- setdiff(required_columns, names(x))

    if (length(missing_columns) > 0) {
      stop(
        "The training metadata is missing required columns: ",
        paste(missing_columns, collapse = ", "),
        call. = FALSE
      )
    }

    invisible(x)
  }

  pretty_dataset_name <- function(dataset) {
    dataset_names <- c(
      keyence = "Keyence",
      chem_screen = "Opera Phenix",
      combined = "Combined"
    )

    out <- unname(dataset_names[dataset])
    ifelse(is.na(out), dataset, out)
  }

  format_yes_no <- function(x) {
    ifelse(is.na(x), NA_character_, ifelse(x, "Yes", "No"))
  }

  contains_token <- function(x, token) {
    !is.na(x) & grepl(token, x, fixed = TRUE)
  }

  format_positive_class_weight <- function(x) {
    ifelse(
      is.na(x),
      NA_character_,
      format(
        round(as.numeric(x), 2),
        nsmall = 2,
        trim = TRUE
      )
    )
  }

  format_initialization <- function(starting_model, model_key = NULL) {
    out <- rep("Random", length(starting_model))

    has_starting_model <- !is.na(starting_model) &
      nzchar(as.character(starting_model)) &
      tolower(as.character(starting_model)) != "none"

    out[has_starting_model] <- "Fine-tuned from Opera Phenix CHT U-Net"

    if (!is.null(model_key)) {
      out[
        has_starting_model & model_key == "model_cht_large"
      ] <- "Opera Phenix CHT checkpoint"
    }

    out
  }

  make_cht_unet_settings_table_df <- function(
      unet_training_hyperparams_df
  ) {
    keep <-
      unet_training_hyperparams_df$dataset %in% c(
        "keyence",
        "chem_screen"
      ) &
      unet_training_hyperparams_df$model_key %in% c(
        "model_cht",
        "model_cht_large"
      )

    x <- unet_training_hyperparams_df[keep, , drop = FALSE]

    x$model_order <- match(
      paste(x$dataset, x$model_key, sep = ":"),
      c(
        "keyence:model_cht",
        "chem_screen:model_cht",
        "chem_screen:model_cht_large"
      )
    )

    x <- x[order(x$model_order), , drop = FALSE]

    data.frame(
      Dataset = pretty_dataset_name(x$dataset),
      Model = ifelse(
        x$model_key == "model_cht_large",
        "Large-image CHT fine-tune",
        "CHT"
      ),
      `Input size` = x$train_dim,
      Initialization = format_initialization(
        x$starting_model,
        x$model_key
      ),
      `Positive class weight` = format_positive_class_weight(x$pos_weight),
      `Percentile normalization` = format_yes_no(
        contains_token(x$aug_type, "normalize")
      ),
      `Rotation (−30° to +30°)` = format_yes_no(
        contains_token(x$aug_type, "rotation")
      ),
      `Batch size` = x$batch_size,
      `Learning rate` = as.numeric(x$learning_rate),
      `Early stopping patience` = x$number_non_improve,
      check.names = FALSE
    )
  }

  make_hspc_unet_settings_table_df <- function(
      unet_training_hyperparams_df
  ) {
    keep <-
      unet_training_hyperparams_df$dataset %in% c(
        "keyence",
        "chem_screen",
        "combined"
      ) &
      unet_training_hyperparams_df$model_key == "model_hspc"

    x <- unet_training_hyperparams_df[keep, , drop = FALSE]

    x$dataset_order <- match(
      x$dataset,
      c("keyence", "chem_screen", "combined")
    )

    x <- x[order(x$dataset_order), , drop = FALSE]

    data.frame(
      Dataset = pretty_dataset_name(x$dataset),
      `Patch size` = x$train_dim,
      Initialization = format_initialization(x$starting_model),
      `Positive class weight` = format_positive_class_weight(x$pos_weight),
      `Percentile normalization` = format_yes_no(
        contains_token(x$aug_type, "normalize")
      ),
      `Rotation (−30° to +30°)` = format_yes_no(
        contains_token(x$aug_type, "rotation")
      ),
      `Batch size` = x$batch_size,
      `Learning rate` = as.numeric(x$learning_rate),
      `Early stopping patience` = x$number_non_improve,
      check.names = FALSE
    )
  }

  make_combined_unet_settings_table_df <- function(
      cht_unet_settings_table_df,
      hspc_unet_settings_table_df
  ) {
    cht_tbl <- cht_unet_settings_table_df |>
      dplyr::mutate(
        `Mask type` = "CHT",
        `Input / patch size` = `Input size`
      ) |>
      dplyr::select(
        `Mask type`,
        Dataset,
        Model,
        `Input / patch size`,
        Initialization,
        `Positive class weight`,
        `Percentile normalization`,
        `Rotation (−30° to +30°)`,
        `Batch size`,
        `Learning rate`,
        `Early stopping patience`
      )

    hspc_tbl <- hspc_unet_settings_table_df |>
      dplyr::mutate(
        `Mask type` = "HSPC",
        Model = "HSPC",
        `Input / patch size` = `Patch size`
      ) |>
      dplyr::select(
        `Mask type`,
        Dataset,
        Model,
        `Input / patch size`,
        Initialization,
        `Positive class weight`,
        `Percentile normalization`,
        `Rotation (−30° to +30°)`,
        `Batch size`,
        `Learning rate`,
        `Early stopping patience`
      )

    dplyr::bind_rows(cht_tbl, hspc_tbl)
  }

  make_combined_unet_gt_table <- function(combined_df) {
    combined_df |>
      gt::gt(
        rowname_col = "Dataset",
        groupname_col = "Mask type"
      ) |>
      gt::fmt_scientific(
        columns = `Learning rate`,
        decimals = 2,
        drop_trailing_zeros = TRUE
      ) |>
      gt::sub_missing(
        columns = gt::everything(),
        missing_text = ""
      ) |>
      gt::tab_options(
        row_group.as_column = TRUE,
      )
  }

  validate_unet_training_metadata(unet_training_hyperparams_df)

  cht_unet_settings_table_df <- make_cht_unet_settings_table_df(
    unet_training_hyperparams_df
  )

  hspc_unet_settings_table_df <- make_hspc_unet_settings_table_df(
    unet_training_hyperparams_df
  )

  combined_unet_settings_table_df <- make_combined_unet_settings_table_df(
    cht_unet_settings_table_df = cht_unet_settings_table_df,
    hspc_unet_settings_table_df = hspc_unet_settings_table_df
  )

  combined_unet_settings_gt <- make_combined_unet_gt_table(
    combined_unet_settings_table_df
  )

  return(combined_unet_settings_gt)
}

combined_unet_settings_gt <- main()

rm(main)
