# Ibrutinib dose-response plot normalized to its untreated HSPC abundance.
#
# Normalization: each score is expressed as % of ibrutinib's mean untreated
# value, separately for each score type (Human Count, Model Count).
# Dose-response curves are fit only to positive treated concentrations using
# raw replicate values.

main <- function() {
  # constants ------------------------------------------------------
  ibrutinib_dodge_width_log <- 0.025

  # ---- data prep ---------------------------------------------------------
  ibrutinib_treated_points <- chem_screen_treatment_counts_df |>
    mutate(
      concentration   = as.numeric(concentration),
      treatment_clean = str_to_lower(treatment),
      tp              = as.numeric(tp),
      fp              = as.numeric(fp),
      model_count     = tp + fp
    ) |>
    select(
      root_name,
      model_treatment,
      treatment,
      treatment_clean,
      concentration,
      mcherry_score,
      model_count
    ) |>
    pivot_longer(
      cols      = c(mcherry_score, model_count),
      names_to  = "score_type",
      values_to = "score"
    ) |>
    mutate(
      score      = as.numeric(score),
      score_type = recode(score_type, mcherry_score = "Human Count", model_count   = "Model Count"),
      is_untreated = treatment_clean == "untreated" |
        concentration == 0
    ) |>
    group_by(model_treatment, score_type) |>
    mutate(
      untreated_mean     = mean(score[is_untreated], na.rm = TRUE),
      untreated_sd       = sd(score[is_untreated], na.rm = TRUE),
      untreated_n        = sum(is_untreated & !is.na(score)),
      hspc_abundance_pct = if_else(
        is.finite(untreated_mean) & untreated_mean != 0,
        100 * score / untreated_mean,
        NA_real_
      )
    ) |>
    ungroup() |>
    filter(model_treatment == "ibrutinib") |>
    mutate(x_log = log10(concentration)) |>
    filter(
      !is_untreated,
      is.finite(concentration),
      concentration > 0,
      is.finite(hspc_abundance_pct)
    ) |>
    # add a dodge
    mutate(
      x_plot = case_when(
        score_type == "Human Count" ~ x_log - ibrutinib_dodge_width_log,
        score_type == "Model Count" ~ x_log + ibrutinib_dodge_width_log,
        TRUE ~ x_log
      )
    )

  # ---- modeling: dr4pl dose-response curves ----------------------------------

  # Single deterministic 4-parameter logistic fit (Mead init, least-squares
  # loss). Stops loudly if dr4pl fails to converge rather than silently
  # producing an empty curve.
  fit_dr4pl_response_curve <- function(fit_df) {
    fit <- dr4pl::dr4pl(
      dose          = fit_df$concentration,
      response      = fit_df$hspc_abundance_pct,
      trend         = "decreasing",
      method.init   = "Mead",
      method.robust = "squared"
    )
    stopifnot("dr4pl fit did not converge" = isTRUE(fit$convergence))
    fit
  }

  predict_dr4pl_response_curve <- function(fit, dose_range, n = 200) {
    # MeanResponse.dr4pl() ignores any `x` argument and always predicts on the
    # original data doses. To predict at a new grid we must use the numeric/theta
    # method: MeanResponse(theta = coef(fit), x = new_doses).
    # Formula: θ[1] + (θ[4]-θ[1]) / (1 + (x/θ[2])^θ[3])
    # θ = c(UpperLimit, IC50, Slope, LowerLimit)
    new_doses <- exp(seq(log(dose_range[1]), log(dose_range[2]), length.out = n))

    # dr4pl does not expose a curve-level confidence interval from MeanResponse,
    # so no ribbon/CI columns are produced here.
    tibble(
      concentration = new_doses,
      fit           = as.numeric(dr4pl::MeanResponse(coef(fit), x = new_doses)),
      x_log         = log10(new_doses)
    )
  }


  # group_modify passes only non-key columns in `df`; keys (model_treatment,
  # score_type) are in `keys`. Pass `df` directly -- it already contains exactly
  # that group's rows.
  ibrutinib_curve_predictions <- ibrutinib_treated_points |>
    group_by(model_treatment, score_type) |>
    group_modify(function(df, keys) {
      predict_dr4pl_response_curve(
        fit        = fit_dr4pl_response_curve(fit_df = df),
        dose_range = range(df$concentration, na.rm = TRUE),
        n          = 200
      )
    }) |>
    ungroup()

  # ---- predictions and summary calculations ----------------------------------
  ibrutinib_response_summary <- ibrutinib_treated_points |>
    group_by(model_treatment, treatment, concentration, score_type) |>
    summarise(
      mean_pct = mean(hspc_abundance_pct, na.rm = TRUE),
      sd_pct   = sd(hspc_abundance_pct, na.rm = TRUE),
      n        = sum(!is.na(hspc_abundance_pct)),
      se_pct   = sd_pct / sqrt(n),
      .groups  = "drop"
    ) |>
    mutate(
      x_log = log10(concentration),
      x_plot = case_when(
        score_type == "Human Count" ~ x_log - ibrutinib_dodge_width_log,
        score_type == "Model Count" ~ x_log + ibrutinib_dodge_width_log,
        TRUE ~ x_log
      )
    )

  # representative images -----------------------------------------
  # Representative images per dose group, closest to that group's mean model
  # count (for picking example crops; zero-count rows excluded as candidates).
  closest_ibrutinib_examples_nonzero_reps <- chem_screen_treatment_counts_df |>
    filter(model_treatment == "ibrutinib") |>
    mutate(
      concentration = as.numeric(concentration),
      treatment_clean = str_to_lower(treatment),
      model_count = as.numeric(tp) + as.numeric(fp),
      dose_group = case_when(
        treatment_clean == "untreated" | concentration == 0 ~ "untreated",
        near(concentration, 3.333, tol = 0.01) ~ "3.333",
        near(concentration, 10, tol = 0.01) ~ "10",
        TRUE ~ NA_character_
      )
    ) |>
    filter(!is.na(dose_group), is.finite(model_count)) |>
    mutate(dose_group = factor(dose_group, levels = c("untreated", "3.333", "10"))) |>
    group_by(dose_group) |>
    # mean includes zero-count replicates
    mutate(mean_model_count = mean(model_count, na.rm = TRUE)) |>
    filter(model_count > 0) |>
    mutate(abs_diff_from_mean = abs(model_count - mean_model_count)) |>
    slice_min(order_by = abs_diff_from_mean,
              n = 1,
              with_ties = FALSE) |>
    ungroup() |>
    arrange(dose_group) |>
    select(
      dose_group,
      root_name,
      model_treatment,
      treatment,
      concentration,
      model_count,
      mean_model_count,
      abs_diff_from_mean,
      tp,
      fp,
      mcherry_score
    )

  # ---- plot ------------------------------------------------------------------

  ibrutinib_doses <- ibrutinib_treated_points |>
    distinct(concentration) |>
    pull(concentration) |>
    sort()

  ibrutinib_drc_plot <- ggplot() +
    geom_hline(
      yintercept = 100,
      linetype = "dashed",
      color = "grey55",
      linewidth = 0.4
    ) +
    geom_line(
      data = ibrutinib_curve_predictions,
      aes(x = x_log, y = fit, color = score_type),
      linewidth = 1,
      na.rm = TRUE
    ) +
    geom_point(
      data = ibrutinib_treated_points,
      aes(x = x_plot, y = hspc_abundance_pct, fill = score_type),
      position = position_jitter(width = ibrutinib_dodge_width_log, height = 0),
      shape = 21,
      color = "black",
      stroke = 0.35,
      alpha = 1,
      size = 2
    ) +
    geom_errorbar(
      data = ibrutinib_response_summary,
      aes(
        x = x_plot,
        ymin = mean_pct - se_pct,
        ymax = mean_pct + se_pct,
        color = score_type
      ),
      width = 0.018,
      linewidth = 0.75
    ) +
    geom_point(
      data = ibrutinib_response_summary,
      aes(x = x_plot, y = mean_pct, fill = score_type),
      shape = 24,
      color = "black",
      size = 2.8
    ) +
    scale_x_continuous(
      breaks = log10(ibrutinib_doses),
      labels = as.character(ibrutinib_doses),
      expand = expansion(mult = c(0.03, 0.03))
    ) +
    scale_y_continuous(labels = scales::label_percent(scale = 1)) +
    scale_fill_brewer(palette = "Dark2") +
    scale_color_brewer(palette = "Dark2") +
    labs(x = "[Ibrutinib] (\u03BCM)",
         y = "HSPC abundance (% untreated)",
         color = NULL,
         fill = NULL) +
    guides(fill = "none") +
    theme(legend.position = "top") +
    theme_x30

  return(ibrutinib_drc_plot)
}

ibrutinib_drc_plot <- main()
ibrutinib_drc_plot

rm(main)
