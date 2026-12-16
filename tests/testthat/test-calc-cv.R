
# Setup ----
dom_example <- list(A = c(5785.1, 5005.6, 5686.3, 5990.8,
                          5235.4, 5340.6, 5272.6, 5905.2),
                    B = c(5708.0, 5300.7, 5339.8, 5393.0,
                          5762.0, 5553.4, 6081.4, 5473.5),
                    C = c(5409.4, 5353.6, 5398.0, 5631.2,
                          5646.1, 5073.4, 5879.2, 5617.5))

# Testing ----
test_that("`calc_cv()` returns the correct values for the Dom set example", {
  cv <- calc_cv(dom_example)
  expect_type(cv, "double")
  expect_equal(cv, c(Intra = 0.050656603606919,
                     Inter = 0.00576366233711441,
                     Total = 0.0509834413562364))
})

test_that("`calc_cv()` needs a non-empty list of non-empty numeric vectors", {
  msg <- "`x` must be a non-empty list of non-empty numeric vectors."
  # a vector was treated as groups of 1 value: `Intra` of 0, with no error
  expect_error(calc_cv(c(1, 2, 3)), msg, fixed = TRUE)
  expect_error(calc_cv(list(a = "a")), msg, fixed = TRUE)   # failed in `*`
  expect_error(calc_cv(list(a = 1:3, b = character(0))), msg, fixed = TRUE)
  expect_error(calc_cv(list()), msg, fixed = TRUE)
  expect_error(calc_cv(NULL), msg, fixed = TRUE)
  expect_error(calc_cv(list(a = 1)), "at least 2 values in total", fixed = TRUE)
})

test_that("`calc_cv()` names do not matter, integers are fine", {
  expect_equal(calc_cv(unname(dom_example)), calc_cv(dom_example))
  expect_equal(calc_cv(list(1:3, 4:6)), calc_cv(list(c(1, 2, 3), c(4, 5, 6))))
})

test_that("`calc_cv()` still errors for a data frame and for `NA`", {
  expect_error(calc_cv(data.frame(a = 1:3)), "recast data.frame", fixed = TRUE)
  expect_error(calc_cv(list(a = c(1, NA))), "`NAs` detected", fixed = TRUE)
})
