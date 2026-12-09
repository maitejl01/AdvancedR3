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
    ggplot2::ggplot(ggplot2::aes(x = value,fill=value)) +
    ggplot2::geom_bar() +
    ggplot2::facet_wrap(ggplot2::vars(name))
}
