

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
