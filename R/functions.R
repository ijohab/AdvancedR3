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
