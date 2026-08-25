#' Assign Temporal Modeling Split
#'
#' Assigns each point to the pre-registered match-level temporal split:
#' train for 2011-2022, validation for 2023, and test for 2024 onward.
#'
#' @param points A point-level tibble with a `date` column.
#' @return The input tibble with a `split` column.
assign_split <- function(points) {
  stopifnot("date" %in% names(points))

  points |>
    dplyr::mutate(
      split = dplyr::case_when(
        lubridate_year(.data$date) >= 2011L & lubridate_year(.data$date) <= 2022L ~ "train",
        lubridate_year(.data$date) == 2023L ~ "valid",
        lubridate_year(.data$date) >= 2024L ~ "test",
        TRUE ~ NA_character_
      ),
      split = factor(.data$split, levels = c("train", "valid", "test"))
    )
}

#' Extract Calendar Year
#'
#' @param x Date-like vector.
#' @return Integer year vector.
lubridate_year <- function(x) {
  as.integer(format(as.Date(x), "%Y"))
}
