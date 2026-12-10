#' Title
#'
#' @param data
#'
#' @returns
#' @export
#'
#' @examples
create_table_descriptive_stats <- function(data) {
  data |>
    dplyr::select(where(is.numeric)) |>
    tidyr::pivot_longer(everything()) |>
    dplyr::group_by(name) |>
    dplyr::summarise(across(value, list(mean = mean, sd = sd)))
}


#' To plot the logical data
#'
#' @param data
#'
#' @returns
#' @export
#'
#' @examples
create_fig_binary_data <- function(data) {
  data |>
    dplyr::select(tidyselect::where(is.logical)) |>
    tidyr::pivot_longer(tidyselect::everything()) |>
    ggplot2::ggplot(ggplot2::aes(x = value)) +
    ggplot2::geom_bar() +
    ggplot2::facet_wrap(dplyr::vars(name))
}


#' Model the results
#'
#' @param data
#' @param model
#'
#' @returns
#' @export
#'
#' @examples
fit_model <- function(data = cv_risk, model = outcome_death ~ score2_10y) {
  subsetted_data <- data |>
    dplyr::select(all.vars(model))

  transformed_data <- subsetted_data |>
    dplyr::mutate(
      across(where(is.numeric), \(x) as.vector(scale(x)))
    )

  fitted_model <- glm(
    formula = model,
    data = transformed_data,
    family = binomial(link = logit)
  )

  fitted_model |>
    broom::tidy(exponentiate = TRUE) |>
    dplyr::mutate(
      model = deparse(model, width.cutoff = 200), .before = everything()
    )
}


#' Run all models
#'
#' @param data
#' @param model_list
#'
#' @returns A data frame with results from all models -
#' @export
#'
#' @examples
fit_all_models_ij <- function(data, model_list) {
  purrr::map(model_list, \(model) fit_model(data, model)) |> purrr::list_rbind()
}

#' Run all models with list in there
#'
#' @param data
#' @param model_list
#'
#' @returns A data frame with results from all models -
#' @export
#'
#' @examples
fit_all_models <- function(data) {
  model_list <- list(
    outcome_death ~ score2_10y,
    outcome_death ~ ascvd_pce_10y,
    outcome_any_cv_event ~ score2_10y,
    outcome_any_cv_event ~ ascvd_pce_10y,
    outcome_death ~ score2_10y + age + gender + smoking + alcohol_use,
    outcome_death ~ ascvd_pce_10y + age + gender + smoking + alcohol_use,
    outcome_any_cv_event ~ score2_10y + age + gender + smoking + alcohol_use,
    outcome_any_cv_event ~ ascvd_pce_10y + age + gender + smoking + alcohol_use
  )

  purrr::map(model_list, \(model) fit_model(data, model)) |>
    purrr::list_rbind() |>
    dplyr::mutate(
      outcome = stringr::word(model, 1),
      predictor = stringr::word(model, 3),
      adjusted = !is.na(stringr::word(model, 4)),
      estimate = round(estimate, 2),
      std.error = round(std.error, 2),
      model_results = paste0(estimate, " (", std.error, ")")
    ) #|>
  # dplyr::filter(!(grepl("Intercept", term))) |>
  # dplyr::select(outcome, predictor, adjusted, model_results)
}


#' Make it into a figure
#'
#' @param models
#'
#' @returns
#' @export
#'
#' @examples
create_plot_model_results <- function(models) {
  models |>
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
    ggplot2::facet_grid(cols = ggplot2::vars(outcome))
}
