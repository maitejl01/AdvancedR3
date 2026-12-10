#' Create a table of descriptive statistics for each column of a dataset
#'
#' @param data
#'
#' @returns A data frame/tibble
#'
create_table_descriptive_stats <- function(data) {
  data |>
    dplyr::select(where(is.numeric)) |>
    tidyr::pivot_longer(everything()) |>
    dplyr::group_by(name) |>
    dplyr::summarise(across(value, list(mean = mean, sd = sd)))
}

#' Create a plot with TRUE and FALSE counts for each variable
#'
#' @param data
#'
#' @returns a bar plot

create_plot_counts <- function(data) {
  data |>
    dplyr::select(where(is.logical)) |>
    tidyr::pivot_longer(everything()) |>
    ggplot2::ggplot(ggplot2::aes(x = value, fill = value)) +
    ggplot2::geom_bar() +
    ggplot2::facet_wrap(ggplot2::vars(name))
}


#' Fits data to a Logistic regression model
#'
#' @param data
#' @param model
#'
#' @returns a table

fit_model <- function(data, model) {
  subsetted_data <- data |>
    dplyr::select(all.vars(model))

  transformed_data <- subsetted_data |>
    dplyr::mutate(
      across(where(is.numeric), \(x) as.vector(scale(x)))
    )

  fitted_model <- stats::glm(
    formula = model,
    data = transformed_data,
    family = stats::binomial(link = logit)
  )

  fitted_model |>
    broom::tidy(exponentiate = T) |>
    dplyr::mutate(
      model = deparse(model, width.cutoff = 200),
      .before = everything()
    )
}

#' Fit all models to a given data frame
#'
#' @param The data frame to fit the models to
#'
#' @returns A data frame with results from all models


fit_all_models <- function(data) {
  list(
    outcome_death ~ score2_10y,
    outcome_death ~ ascvd_pce_10y,
    outcome_any_cv_event ~ score2_10y,
    outcome_any_cv_event ~ ascvd_pce_10y,
    outcome_death ~ score2_10y + age + gender + smoking + alcohol_use,
    outcome_death ~ ascvd_pce_10y + age + gender + smoking + alcohol_use,
    outcome_any_cv_event ~ score2_10y + age + gender + smoking + alcohol_use,
    outcome_any_cv_event ~ ascvd_pce_10y + age + gender + smoking + alcohol_use
  ) |>
    purrr::map(\(model) fit_model(data, model)) |>
    purrr::list_rbind() |>
    dplyr::mutate(
      outcome = stringr::word(model, 1),
      predictor = stringr::word(model, 3),
      .before = tidyselect::everything()
    )  |>
    dplyr::mutate(
      dplyr::across(
        where(is.numeric), \(x) as.vector(round(x, 2))
      ),
      estimate_se = paste(estimate," (", std.error,")",sep=""),
      .after = model
    )
}


#' Plot with results from models
#'
#' @param results
#'
#' @returns Plot

create_plot_model_results <- function(results) {
  results |>
    dplyr::filter(str_detect(term, predictor)) |> # removed intercepts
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
    ggplot2::geom_pointrange(position = position_dodge(width = 0.2)) +
    ggplot2::geom_vline(xintercept = 1, linetype = "dashed") +
    ggplot2::facet_grid(cols = vars(outcome)) # in faceting you have to use vars() to set column
}
