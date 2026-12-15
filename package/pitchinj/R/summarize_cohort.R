#' Summarize the characteristics of a cohort
#' 
#' This function returns a list of numbers describing a cohort, including the number of
#' pitcher-season, the average follow-up, the overall injury rate, and other information.
#' 
#' @param data table of year-over-year pitcher-season data used to train models
#' @param cohort string, either "full", "majors" or "minors", specifying the cohort to summarize
#' @param outcome string, either "hits" or "ucl", specifies outcome used for injury rate
#' 
#' @returns a list of numbers summarizing the cohort
#' 
#' @examples
#' \dontrun{
#' summarize_cohort(data_year_over_year, cohort = "full", outcome = "hits")
#' }
#' 
#' @export
summarize_cohort <- function(data,
                             cohort = c("full", "matched", "majors", "minors"),
                             outcome = c("hits", "ucl")) {
  cohort <- match.arg(cohort)
  outcome <- match.arg(outcome)
  data_cohort <- data_year_over_year |>
    dplyr::inner_join(
      y = pitchinj::subset_pitchers(data = data_year_over_year)[[cohort]],
      by = c("player_id", "year")
    ) |>
    dplyr::mutate(
      pitches = !!rlang::sym(glue::glue("pitches_{outcome}")),
      severity = !!rlang::sym(glue::glue("severity_{outcome}"))
    )
  n <- nrow(data_cohort)
  distinct_pitchers <- length(unique(data_cohort$player_id))
  n_majors <- nrow(dplyr::filter(data_cohort, level_coarse == "majors"))
  n_minors <- nrow(dplyr::filter(data_cohort, level_coarse == "minors"))
  n_starter <- nrow(dplyr::filter(data_cohort, role == "starter"))
  n_reliever <- nrow(dplyr::filter(data_cohort, role == "reliever"))
  mean_age <- mean(data_cohort$age)
  rate_past_injury <- mean(data_cohort$past_injury)
  mean_pitches <- mean(data_cohort$pitches)
  n_injury <- nrow(dplyr::filter(data_cohort, severity != "none"))
  rate_injury <- n_injury / n
  rate_injury_per_1000 <- rate_injury / mean_pitches * 1000
  return(
    list(
      n = format(n, big.mark = ","),
      distinct_pitchers = format(distinct_pitchers, big.mark = ","),
      n_majors = format(n_majors, big.mark = ","),
      n_minors = format(n_minors, big.mark = ","),
      n_starter = format(n_starter, big.mark = ","),
      n_reliever = format(n_reliever, big.mark = ","),
      mean_age = round(mean_age, 1),
      rate_past_injury = glue::glue("{round(100 * rate_past_injury, 1)}%"),
      mean_pitches = format(round(mean_pitches), big.mark = ","),
      n_injury = format(n_injury, big.mark = ","),
      rate_injury = glue::glue("{round(100 * rate_injury, 1)}%"),
      rate_injury_per_1000 = round(rate_injury_per_1000, 3)
    )
  )
}