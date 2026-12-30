#' Minimum number of values required by each option
#'
#' @param aim the option selected in the first page of the app.
#'
#' @return an integer value, being the number of values for each group.
#'
#' @noRd
min_values <- function(aim) {
  switch(
    aim,
    "2samples" = 5L,
    "2samples_par" = 5L,
    "1sample_mu" = 5L,
    "1sample_sigma" = 5L,
    "2values_unc" = 1L
  )
}

#' Position of the highest and of the lowest value
#'
#' @description With equal values, \code{which.max} and \code{which.min} return
#'  the same position and a group would be compared with itself. This function
#'  always returns two different positions.
#'
#' @param x a numeric vector with at least two values.
#'
#' @return a named vector of integers, being \code{max} and \code{min} the
#'  positions of the highest and lowest value, respectively.
#'
#' @noRd
extremes <- function(x) {
  positions <- order(x, decreasing = TRUE)

  c(max = positions[1], min = positions[length(positions)])
}
