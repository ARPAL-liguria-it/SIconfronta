# Regression tests for the defects fixed in v1.4.0

test_that("small numbers are not considered equal to each other", {
  values <- c(1, 2, 3, 5, 8, 9)
  data <- function(x) data.frame(response = x, group = "a", outlier = FALSE)

  # the result can't depend on the unit of measurement
  for (scale in c(1e-15, 1e-11, 1, 1e9)) {
    expect_null(test_problem(data(values * scale), minval = 5L), info = paste(scale))
    expect_equal(fct_shapiro(values * scale)$pvalue, fct_shapiro(values)$pvalue,
                 info = paste(scale))
  }
  # equal values, also when they differ for the rounding of the calculations only
  for (x in c(0, 1e-11, 5, 1e9)) {
    expect_match(test_problem(data(rep(x, 6)), minval = 5L), "tutti uguali", info = paste(x))
  }
  expect_match(test_problem(data(rep(c(0.3, 0.1 + 0.2), 3)), minval = 5L), "tutti uguali")
})

test_that("the minimum number of values of each option is unchanged", {
  expect_equal(vapply(c("2samples", "2samples_par", "1sample_mu", "1sample_sigma",
                        "2values_unc"), min_values, integer(1), USE.NAMES = FALSE),
               c(5L, 5L, 5L, 5L, 1L))

  data <- data.frame(response = c(1:5, 1:5), group = rep(c("a", "b"), each = 5),
                     outlier = FALSE)
  expect_null(test_problem(data, minval = 5L))
  # each group is considered, also when all of its values were removed
  data$outlier[1] <- TRUE
  expect_match(test_problem(data, minval = 5L), "almeno 5 valori")
  data$outlier[1:5] <- TRUE
  expect_match(test_problem(data, minval = 5L), "almeno 5 valori")
})

test_that("each accordion of the first page has its own id", {
  html <- as.character(mod_aim01_ui("x"))
  ids <- regmatches(html, gregexpr('(?<=id=")help_[^"]+', html, perl = TRUE))[[1]]
  expect_length(ids, 5)
  expect_equal(anyDuplicated(ids), 0)
})
