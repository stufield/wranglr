# Setup ----
data <- withr::with_seed(101,
  data.frame(
    seq.1212.1 = rnorm(10, mean = 1000, sd = 25),
    seq.2929.5 = rnorm(10, mean = 2000, sd = 25),
    foo        = runif(10),
    row.names  = LETTERS[1:10L]
  ))
feats <- c("seq.1212.1", "seq.2929.5", "foo")


# Testing ----
test_that("`scale_features()` returns unchanged object when scalars are 1.0", {
  ref <- setNames(rep_len(1.0, length(feats)), feats)
  new <- scale_features(data, ref)
  expect_equal(data, new)
})

test_that("specific analytes are scaled with non-1.0 values", {
  ref <- setNames(c(0.75, 1.1, 1.25), feats)
  # re-order puts reference out of order
  ref <- ref[c(2L, 3L, 1L)]
  a <- scale_features(data, ref)
  expect_s3_class(a, class(data))
  expect_equal(a$seq.2929.5, data$seq.2929.5 * 1.10)
  expect_equal(a$seq.1212.1, data$seq.1212.1 * 0.75)
  expect_equal(a$foo, data$foo * 1.25)
})

# Warnings & Errors ----
test_that("extra refernce analytes are ignored with a warning", {
  # extra scaling analytes in reference
  ref <- setNames(rep(1.0, length(feats)), feats)
  ref <- ref[c(2L, 3L, 1L)]
  ref <- c(ref, bar = 1.0)  # add 1 extra variable
  expect_warning(
    new <- scale_features(data, ref),
    "There are extra scaling values (1) in the reference.",
    fixed = TRUE
  )
  expect_equal(data, new)
})

test_that("missing analytes are skipped with a warning", {
  ref <- setNames(rep(1.0, length(feats)), feats)[-2L]
  expect_warning(
    new <- scale_features(data, ref),
    "Missing scalar value for (1) features. They will not be transformed.",
    fixed = TRUE
  )
  expect_equal(data, new)
})

test_that("no matches returns identical object, with a warning", {
  ref <- c(seq.1234.56 = 1.234)
  expect_warning(
    new <- scale_features(data, ref),
    "No matches in `scale_vec` ... returning original data"
  )
  expect_equal(data, new)
})

# Non-numeric columns and bad `scale_vec` ----
test_that("non-numeric columns are not 'missing scalars'", {
  # every column was a "feature": a character column gave a spurious warning
  d <- data.frame(id = c("a", "b"), x = 1:2, y = 3:4)
  expect_no_warning(new <- scale_features(d, c(x = 2, y = 10)))
  expect_equal(new, data.frame(id = c("a", "b"), x = c(2, 4), y = c(30, 40)))
  expect_equal(new$id, d$id)
})

test_that("a scalar for a non-numeric column is ignored with the 'extra' warning", {
  d <- data.frame(id = c("a", "b"), x = 1:2)
  # used to fail with "non-numeric argument to binary operator"
  expect_warning(
    new <- scale_features(d, c(x = 2, id = 5)),
    "There are extra scaling values (1) in the reference.",
    fixed = TRUE
  )
  expect_equal(new$x, c(2, 4))
  expect_equal(new$id, d$id)
})

test_that("`scale_vec` must be a named numeric vector", {
  msg <- "`scale_vec` must be a named numeric vector."
  d <- data.frame(x = 1:2)
  expect_error(scale_features(d, c(2, 10)), msg, fixed = TRUE)   # unnamed
  expect_error(scale_features(d, NULL), msg, fixed = TRUE)
  expect_error(scale_features(d, c(x = "2")), msg, fixed = TRUE)
  expect_error(scale_features(d, setNames(2, NA_character_)), msg, fixed = TRUE)
  expect_error(scale_features(1:3, c(x = 2)), "must be a `data.frame`",
               fixed = TRUE)
})

test_that("tibbles and row names are kept", {
  d <- data.frame(x = 1:2, row.names = c("r1", "r2"))
  expect_equal(rownames(scale_features(d, c(x = 2))), c("r1", "r2"))
  tb <- scale_features(tibble::tibble(id = c("a", "b"), x = 1:2), c(x = 2))
  expect_s3_class(tb, "tbl_df")
  expect_equal(tb$x, c(2, 4))
})

# `.transform()` ----
test_that("`.transform()` scales columns (dim 2) or rows (dim 1)", {
  m <- matrix(1:6, nrow = 2L)
  expect_equal(.transform(m, c(1, 10, 100)), t(t(m) * c(1, 10, 100)))
  expect_equal(.transform(m, c(2, 3), dim = 1L), m * c(2, 3))
  expect_equal(.transform(data.frame(a = 1:2, b = 3:4), c(10, 1)),
               matrix(c(10, 20, 3, 4), 2L, dimnames = list(NULL, c("a", "b"))))
})

test_that("`.transform()` checks `v` against the dimension", {
  m <- matrix(1:6, nrow = 2L)
  expect_error(.transform(m, c(1, 2)), "length(v) == ncol(x)", fixed = TRUE)
  expect_error(.transform(m, c(1, 2, 3), dim = 1L), "length(v) == nrow(x)",
               fixed = TRUE)
  expect_error(.transform(m, 1, dim = 3L), "dim %in% 1:2L", fixed = TRUE)
})
