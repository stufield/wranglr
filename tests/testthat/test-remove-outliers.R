# Setup ----
N <- 10
x <- withr::with_seed(101, rnorm(N, mean = 1000, sd = 2))
x1 <- c(x, 5500)              # add outlier


# Testing ----
test_that("remove_outliers() gives expected output when y = NULL", {
  out_x <- remove_outliers(x)   # no outliers
  expect_equal(out_x$x, x)     # same

  expect_s3_class(out_x, "tbl_df")
  expect_equal(dim(out_x), c(N, 2))
  expect_named(out_x, c("x", "y"))
  expect_true(all(is.na(out_x$y)))
  expect_type(out_x$x, "double")
  expect_type(out_x$y, "double")
  # with final row outlier
  out_x1 <- remove_outliers(x1)
  expect_identical(out_x1, out_x)  # identical; no need to test above again
})

test_that("remove_outliers() gives expected output when y != NULL (paired)", {
  y <- LETTERS[seq_along(x)]
  out <- remove_outliers(x, y)       # no outliers
  expect_equal(out, tibble(x, y))   # tibble with x & y
  expect_equal(dim(out), c(N, 2))
  expect_named(out, c("x", "y"))
  expect_type(out$x, "double")
  expect_type(out$y, "character")
  # with final row outlier
  y1 <- LETTERS[seq_along(x1)]
  expect_equal(remove_outliers(x1, y1), out)
})

test_that("log-space data are back-transformed before the fold-change test", {
  # the fold-change criterion is meaningless in log space (3 vs 5): without the
  # `10^` the outlier would not be found
  out <- remove_outliers(log10(x1))
  expect_equal(nrow(out), N)
  expect_equal(out$x, log10(x))
  # linear and log-space input remove the same rows
  expect_equal(remove_outliers(x1)$x, 10^remove_outliers(log10(x1))$x)
})

test_that("a numeric `y` is also screened and the outlier rows are pooled", {
  # outliers in different rows of `x` and `y`: both rows are removed
  xx <- c(x, 5500, x[1L])               # row N + 1 is the outlier of x
  yy <- c(rep(1000, N), 1000, 200000)   # row N + 2 is the outlier of y
  yy <- yy + c(withr::with_seed(2, rnorm(N + 2L, sd = 2)))
  out <- remove_outliers(xx, yy)
  expect_equal(nrow(out), N)
  expect_equal(out$x, x)
  expect_equal(out$y, yy[seq_len(N)])
  # `y` in log space too
  out_log <- remove_outliers(xx, log10(yy))
  expect_equal(nrow(out_log), N)
})

test_that("a non-numeric `y` is carried, not screened", {
  yy  <- LETTERS[seq_along(x1)]
  out <- remove_outliers(x1, yy)
  expect_equal(out$y, LETTERS[seq_along(x)])
})

test_that("`type = 'parametric'` and `...` are passed to `get_outliers()`", {
  out <- remove_outliers(x1, type = "parametric")
  expect_s3_class(out, "tbl_df")
  expect_lt(nrow(out), nrow(tibble::tibble(x = x1)))
  # a stricter fold criterion leaves the outlier in
  expect_equal(nrow(remove_outliers(x1, fold_crit = 1e6)), N + 1L)
})
