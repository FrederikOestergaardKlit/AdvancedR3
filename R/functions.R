#' create_table_descriptive_stats summarises numeric variables by mean and sd
#'
#' @param data takes a data set
#'
#' @returns A data.frame/tibble
create_table_descriptive_stats <- function(data) {
  data |>
    dplyr::select(dplyr::where(is.numeric)) |>
    tidyr::pivot_longer(everything()) |>
    dplyr::summarise(dplyr::across(value, list(mean = mean, sd = sd)), .by = name)
}

#' create_plot_counts creates a bar plot
#'
#' @param data
#'
#' @returns A plot object
create_plot_counts <- function(data) {
  data |>
    dplyr::select(dplyr::where(is.logical)) |>
    tidyr::pivot_longer(dplyr::everything()) |>
    dplyr::mutate(name = snakecase::to_sentence_case(name)) |>
    ggplot2::ggplot(ggplot2::aes(value, fill = value)) +
    ggplot2::geom_bar() +
    ggplot2::facet_wrap(ggplot2::vars(name)) +
    ggplot2::labs(
      x = NULL,
      y = "Number of individuals"
    ) +
    ggplot2::theme_classic() +
    ggplot2::theme(legend.position = "none") +
    ggplot2::scale_fill_viridis_d()
}


#' fit_model fits a logistic regression based on a specified model formula
#'
#' @param data data in use
#' @param model model formula
#'
#' @returns A tibble
fit_model <- function(data, model) {
  subsetted_data <- data |>
    dplyr::select(all.vars(model))

  transformed_data <- subsetted_data |>
    dplyr::mutate(dplyr::across(dplyr::where(is.numeric), \(x) as.vector(scale(x))))

  fitted_model <- stats::glm(
    formula = model,
    data = transformed_data,
    family = stats::binomial(link = logit)
  )

  fitted_model |>
    broom::tidy(exponentiate = TRUE) |>
    dplyr::mutate(
      model = deparse(model, width.cutoff = 200), .before = dplyr::everything()
    )
}


#' fit_all_models maps fit_model to all models
#'
#' @param data data in use
#'
#' @returns A tibble
fit_all_models <- function(data) {
  list(
    # Base models death
    outcome_death ~ score2_10y,
    outcome_death ~ ascvd_pce_10y,

    # Adjusted models death
    outcome_death ~ score2_10y + age + gender + smoking + alcohol_use,
    outcome_death ~ ascvd_pce_10y + age + gender + smoking + alcohol_use,

    # Base models cv_event
    outcome_any_cv_event ~ score2_10y,
    outcome_any_cv_event ~ ascvd_pce_10y,

    # Adjusted models cv_event
    outcome_any_cv_event ~ score2_10y + age + gender + smoking + alcohol_use,
    outcome_any_cv_event ~ ascvd_pce_10y + age + gender + smoking + alcohol_use
  ) |>
    purrr::map(\(model) fit_model(data, model)) |>
    purrr::list_rbind() |>
    dplyr::mutate(
      outcome = stringr::word(model, 1),
      predictor = stringr::word(model, 3),
      .before = tidyselect::everything()
    )
}

#' plots model results
#'
#' @param results the model results
#'
#' @returns Plot
create_plot_model_results <- function(results) {
  results |>
    dplyr::filter(stringr::str_detect(term, predictor)) |>
    dplyr::mutate(model = dplyr::case_when(
      stringr::str_count(model, "\\w+") > 3 ~ "Adjusted",
      .default = "Unadjusted"
    )) |>
    ggplot2::ggplot(ggplot2::aes(
      y = predictor,
      x = estimate,
      xmin = estimate - std.error,
      xmax = estimate + std.error,
      colour = model
    )) +
    ggplot2::geom_pointrange(position = ggplot2::position_dodge(width = 0.2)) +
    ggplot2::geom_vline(xintercept = 1, linetype = "dashed") +
    ggplot2::labs(
      x = "OR (SE)",
      y = "Predictor"
    ) +
    ggplot2::facet_grid(cols = ggplot2::vars(outcome)) +
    ggplot2::theme_minimal() +
    ggplot2::scale_colour_viridis_d()
}
