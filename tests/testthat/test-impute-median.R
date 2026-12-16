
x <- withr::with_seed(101, sample(c("fat", "moose", "cat"),
                                  10L, replace = TRUE))
x <- c(x, NA_character_)

# character ----
test_that("the `impute_median()` character method fills `NA` with an existing value", {
  out <- withr::with_seed(1, impute_median(x))
  expect_equal(out[-11L], x[-11L])          # the rest is untouched
  expect_true(out[11L] %in% unique(na.omit(x)))
  expect_false(anyNA(out))
  expect_equal(impute_median(x[-11L]), x[-11L])   # no `NA`: unchanged
})

test_that("the `impute_median()` character method is weighted by frequency", {
  # the weights belonged to the wrong values: a value that makes up 90% was
  # drawn about 10% of the time (and the reverse)
  y   <- c(rep("b", 90L), rep("a", 10L), rep(NA, 2000L))
  out <- withr::with_seed(1, impute_median(y))
  p_b <- mean(out[101:2100] == "b")
  expect_gt(p_b, 0.87)
  expect_lt(p_b, 0.93)
  expect_equal(out[1:100], y[1:100])
})

test_that("the `impute_median()` character method allows more `NA` than values", {
  # used to fail: "cannot take a sample larger than the population"
  y <- c("a", "b", NA, NA, NA, NA)
  out <- withr::with_seed(1, impute_median(y))
  expect_false(anyNA(out))
  expect_true(all(out %in% c("a", "b")))
  expect_equal(impute_median(c("a", NA, NA)), c("a", "a", "a"))
})

test_that("the `impute_median()` character method errors if all are `NA`", {
  expect_error(impute_median(c(NA_character_, NA)), "no non-missing values",
               fixed = TRUE)
})

# factor ----
test_that("the `impute_median()` factor method keeps the levels", {
  y   <- factor(x, levels = c("cat", "fat", "moose", "unused"))
  out <- withr::with_seed(1, impute_median(y))
  expect_s3_class(out, "factor")
  expect_equal(levels(out), levels(y))
  expect_equal(out[-11L], y[-11L])
  expect_false(anyNA(out))
  expect_true(as.character(out[11L]) %in% unique(na.omit(x)))
})

# numeric ----
test_that("the `impute_median()` numeric method is correct", {
  withr::with_seed(101, {
    x    <- rnorm(100)
    NAs  <- sample(length(x), 5L)
  })
  x[NAs] <- NA
  x_med  <- median(x, na.rm = TRUE)
  y      <- impute_median(x)
  expect_type(x, "double")
  expect_type(y, "double")
  expect_length(x, 100L)
  expect_length(y, 100L)
  expect_equal(mean(is.na(x)), 0.05)
  expect_equal(sum(y[ NAs ] == x_med), 5)
  expect_equal(y[ NAs ], rep(x_med, 5))
  expect_type(median(x), "double")
  expect_equal(median(x), as.numeric(NA))
  expect_equal(median(x, na.rm = TRUE), x_med)
  expect_equal(median(y), 0.0584654978495017)
  expect_equal(all(y == x), NA)
  expect_true(all(y == x, na.rm = TRUE))
})

test_that("the `impute_median()` data.frame method is correct", {
  x <- matrix(1:100, ncol = 10L)
  diag(x) <- NA_real_
  x <- data.frame(x)
  expect_s3_class(x, "data.frame")
  expect_equal(sum(x, na.rm = TRUE), 4545)   # pre-impute
  y <- impute_median(x)
  expect_s3_class(y, "data.frame")
  expect_equal(sum(y), 5050)                 # post-impute
  expect_equal(diag(data.matrix(y)),
               c(6, 16, 26, 36, 46, 55, 65, 75, 85, 95))  # check diag
})

test_that("the `impute_median()` matrix method is correct", {
  x <- matrix(1:100, ncol = 10L)
  expect_true(is.matrix(x))
  diag(x) <- NA
  expect_equal(sum(x, na.rm = TRUE), 4545)   # pre-impute
  y <- impute_median(x)
  expect_true(is.matrix(y))
  expect_equal(sum(y), 5050)                 # post-impute
  expect_equal(diag(y), c(6, 16, 26, 36, 46, 55, 65, 75, 85, 95))  # check diag
})

test_that("the `impute_median()` default method errors for other classes", {
  expect_error(impute_median(list(1, NA)), "Couldn't find a S3 method",
               fixed = TRUE)
  expect_error(impute_median(NULL), "'NULL'", fixed = TRUE)
})
