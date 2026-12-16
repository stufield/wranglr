
# Setup ----
n    <- table(mtcars$vs)
up   <- unname(n[which.max(n)])
down <- unname(n[which.min(n)])

# Testing ----
test_that("rebalance() generates expected values with up-sampling", {
  si <- withr::with_seed(1, rebalance(mtcars, "vs", "down"))
  expect_equal(nrow(si), 2 * down)
  expect_equal(c(table(si$vs)), c(`0` = down, `1` = down))
})

test_that("rebalance() generates expected values with down-sampling", {
  si <- withr::with_seed(1, rebalance(mtcars, "vs", "up"))
  expect_equal(nrow(si), 2 * up)
  expect_equal(c(table(si$vs)), c(`0` = up, `1` = up))
})

test_that("the `tidyselect` works for unquoted strings", {
  a <- withr::with_seed(1, rebalance(mtcars, "vs"))
  myvar <- "vs"
  b <- withr::with_seed(1, rebalance(mtcars, myvar))
  c <- withr::with_seed(1, rebalance(mtcars, vs))
  expect_equal(a, b)
  expect_equal(a, c)
})

test_that("`var` must have exactly 2 distinct values, with a clear error", {
  # it was "length(unique(spl_vec)) == 2L is not TRUE"
  msg <- "`var` must have exactly 2 distinct values"
  expect_error(rebalance(mtcars, cyl), msg, fixed = TRUE)          # 3 classes
  expect_error(rebalance(mtcars[mtcars$am == 1, ], am), msg, fixed = TRUE)  # 1
  # a missing value counts as a value of its own
  d <- data.frame(g = c("a", "b", NA, "a"), v = 1:4)
  expect_error(rebalance(d, g), msg, fixed = TRUE)
})

test_that("a missing `var` is an error from the data", {
  expect_error(rebalance(mtcars, not_a_column), "not_a_column")
})

test_that("`method` is matched", {
  expect_error(rebalance(mtcars, vs, "sideways"), "should be one of")
  si <- withr::with_seed(1, rebalance(mtcars, vs, "d"))
  expect_equal(nrow(si), 2 * down)
})
