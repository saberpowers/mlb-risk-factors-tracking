
tab_vendor_translation <- function(vendor_translation) {

  vendor_translation |>
    dplyr::filter(!is.na(standard_error)) |>
    dplyr::mutate(
      pitch_type = factor(
        x = pitch_type_new,
        # specify levels to get desired row ordering
        levels = c("FB", "SI", "CT", "SL", "SW", "CB", "KC", "CH", "SF")
      ),
      # translation is hawkeye minus trackman, and bias is trackman minus hawkeye (the negative)
      bias = glue::glue("{-signif(translation, 2)} ± {signif(standard_error, 2)}")
    ) |>
    dplyr::select(pitch_type, metric, bias) |>
    tidyr::pivot_wider(names_from = metric, values_from = bias) |>
    dplyr::arrange(pitch_type) |>
    dplyr::select(
      pitch_type, p_release_speed, p_release_spin_rate, x_break_hand, z_break_induced, x_release
    ) |>
    flextable::flextable() |>
    flextable::set_header_labels(
      pitch_type = "Pitch Type",
      p_release_speed = "Release Speed",
      p_release_spin_rate = "Spin Rate",
      x_break_hand = "Horizontal Break",
      z_break_induced = "Vertical Break",
      x_release = "Lateral Release Position"
    ) |>
    flextable::align(
      j = ~ pitch_type + p_release_speed + p_release_spin_rate + x_break_hand + z_break_induced + x_release,
      align = "center",
      part = "all"
    ) |>
    flextable::add_header_row(values = c("", "Estimated Bias (TrackMan minus Hawk-Eye)"), colwidths = c(1, 5)) |>
    flextable::hline(i = 1, border = officer::fp_border(width = 0), part = "header") |>
    flextable::vline(j = 1) |>
    flextable::set_table_properties(layout = "autofit")
}

tab_multivariate <- function(object) {

  object |>
    pitchinj::summarize_log_odds_regression(
      type_p_value = "ballistics",
      effect_unit = object$effect_unit,
      format_pretty = TRUE
    ) |>
    dplyr::mutate(
      unit = ifelse(grepl("Usage", variable), glue::glue("{10 * unit}%"), as.character(unit))
    ) |>
    flextable::flextable() |>
    flextable::set_header_labels(
      variable = "Feature",
      unit = "Effect Unit",
      effect = "Effect",
      interval = "95% Conf. Int.",
      p_value = "p"
    ) |>
    flextable::align(j = ~ unit + effect + interval + p_value, align = "center", part = "all") |>
    flextable::hline(i = c(4, 9)) |>
    flextable::vline(j = 2) |>
    flextable::bold(i = ~ dplyr::coalesce(significant, FALSE), j = ~ p_value) |>
    flextable::delete_columns("significant") |>
    flextable::set_table_properties(layout = "autofit")
}




tab_univariate <- function(coxph_univariate) {

  univariate_table <- NULL
  univariate_features <- pitchinj::get_features(model = "univariate", type = "ballistics")
  for (feature in univariate_features) {
    univariate_row <- pitchinj::summarize_log_odds_regression(
      fit = coxph_univariate$hits[[feature]],
      effect_unit = coxph_univariate$hits[[feature]]$effect_unit,
      grouped_features = NULL,
      bold_p_value_threshold = 0,
      format_pretty = TRUE
    ) |>
      dplyr::slice(dplyr::n())    # the feature of interest is the last one by design
    univariate_table <- dplyr::bind_rows(univariate_table, univariate_row)
  }

  univariate_table |>
    dplyr::select(variable, n, mean, sd, unit, effect, interval) |>
    dplyr::mutate(
      mean = ifelse(grepl("Usage", variable), glue::glue("{10 * mean}%"), as.character(mean)),
      sd = ifelse(grepl("Usage", variable), glue::glue("{10 * sd}%"), as.character(sd)),
      unit = ifelse(grepl("Usage", variable), glue::glue("{10 * unit}%"), as.character(unit))
    ) |>
    flextable::flextable() |>
    flextable::set_header_labels(
      variable = "Feature",
      n = "N",
      mean = "Mean",
      sd = "SD",
      unit = "Effect Unit",
      effect = "Effect",
      interval = "95% Conf. Int."
    ) |>
    flextable::align(j = ~ mean + sd + unit + effect + interval, align = "center", part = "all") |>
    flextable::hline(i = c(9, 15)) |>
    flextable::vline(j = 5) |>
    flextable::set_table_properties(layout = "autofit")
}
