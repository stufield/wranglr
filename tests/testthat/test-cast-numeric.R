
# Setup ----
# Testing ----
# S3 methods
test_that("`cast_numeric()` character class converted when possible", {
  expect_equal(letters, cast_numeric(letters))
  x <- c("0.1", "0.2")
  expect_equal(cast_numeric(x), c(0.1, 0.2))
  expect_equal(cast_numeric(c(x, NA_character_)), c(0.1, 0.2, NA_real_)) # NAs converted
  x <- c(x, "foo")
  expect_equal(cast_numeric(x), x) # non-convertable strings are not
})

test_that("`cast_numeric()` integer class is NOT converted", {
  expect_equal(cast_numeric(1L), 1L)
  expect_equal(cast_numeric(NA_integer_), NA_integer_)
})

test_that("`cast_numeric()` factor class is converted on request", {
  x <- factor(c("A", "B"))
  expect_equal(cast_numeric(x), 1:2)
  expect_equal(cast_numeric(x, coerce_factor = FALSE), x)
})

test_that("`cast_numeric()` logical is converted correctly", {
  expect_equal(cast_numeric(c(TRUE, FALSE)), 1:0)
})

test_that("`cast_numeric()` list is converted correctly", {
  x <- list(a = 1:2L, b = "0.5", c = factor(c("A", "B")), d = TRUE)
  expect_equal(
    cast_numeric(x),
    list(a = 1:2L, b = 0.5, c = 1:2, d = 1)
  )
  expect_equal(
    cast_numeric(x, coerce_factor = FALSE),
    list(a = 1:2L, b = 0.5, c = factor(c("A", "B")), d = 1)
  )
})

# data frame/tibble ----
test_that("`cast_numeric()` data frame method", {
  tbl <- withr::with_seed(101, {
    tibble::tibble(
      id     = 1:20,                    # NO
      chr_id = as.character(1:20),      # YES
      logic  = sample(c(TRUE, FALSE), 20, replace = TRUE), # YES
      fact   = factor(letters[1:20L]),  # YES or NO depending on coerce_factor
      num    = rnorm(20),               # YES
      x      = rep(c("foo", "bar"), each = 10), # NO
      y      = c(as.character(runif(19)), NA_character_), # YES; only 1 NA, 5% total
      z      = as.character(rnorm(20))  # YES
    )
  })

  # maintains same class
  expect_equal(class(cast_numeric(tbl)), class(tbl))
  expect_equal(class(cast_numeric(simdata)), class(simdata))
  tbl2 <- as.data.frame(tbl)
  expect_equal(class(cast_numeric(tbl2)), class(tbl2))

  # only converts the correct columns
  new <- cast_numeric(tbl)
  expect_named(new, names(tbl))
  expect_equal(new$id, tbl$id)
  expect_equal(new$num, tbl$num)
  expect_equal(new$x, tbl$x)
  expect_equal(new$fact, as.numeric(tbl$fact))       # coerce a factor
  expect_equal(new$chr_id, as.numeric(tbl$chr_id))   # should change
  expect_equal(new$logic, as.numeric(tbl$logic))     # should change
  expect_equal(new$y, as.numeric(tbl$y))             # should change
  expect_equal(new$z, as.numeric(tbl$z))             # should change
  # counts
  expect_equal(c(table(vapply(new, class, ""))),
               c(character = 1, integer = 1, numeric = 6))

  # `coerce_factor = FALSE` is obeyed
  new <- cast_numeric(tbl, coerce_factor = FALSE)
  expect_equal(new$fact, tbl$fact)   # no change
  expect_equal(c(table(vapply(new, class, character(1)))),
               c(character = 1, factor = 1, integer = 1, numeric = 5))
})

# dates and row names ----
test_that("`cast_numeric()` does not convert dates and date-times", {
  # they were converted to the number of days/seconds since 1970
  d  <- as.Date("2020-01-02") + 0:1
  tm <- as.POSIXct("2020-01-02 03:04:05", tz = "UTC") + 0:1
  expect_identical(cast_numeric(d), d)
  expect_identical(cast_numeric(tm), tm)
  expect_identical(cast_numeric(as.POSIXlt(tm)), as.POSIXlt(tm))
  expect_identical(cast_numeric(list(a = d))$a, d)
})

test_that("`cast_numeric()` keeps date columns of a data frame", {
  df  <- data.frame(d = as.Date("2020-01-02") + 0:1, s = c("1", "2"))
  new <- cast_numeric(df)
  expect_s3_class(new$d, "Date")
  expect_equal(new$d, df$d)
  expect_equal(new$s, c(1, 2))
})

test_that("`cast_numeric()` keeps row names, attributes and class", {
  # row names were reset to 1, 2, ...
  df <- data.frame(a = c("1", "2"), b = c("x", "y"), row.names = c("r1", "r2"))
  attr(df, "extra") <- "kept"
  new <- cast_numeric(df)
  expect_equal(rownames(new), c("r1", "r2"))
  expect_equal(attr(new, "extra"), "kept")
  expect_equal(new$a, c(1, 2))
  expect_equal(new$b, c("x", "y"))
  tb <- tibble::tibble(a = c("1", "2"))
  expect_s3_class(cast_numeric(tb), "tbl_df")
  expect_equal(cast_numeric(tb)$a, c(1, 2))
})

test_that("`cast_numeric()` of an empty data frame and non-syntactic names", {
  expect_equal(cast_numeric(data.frame()), data.frame())
  df <- data.frame(`a b` = "1", check.names = FALSE)
  expect_named(cast_numeric(df), "a b")
})

test_that("`cast_numeric()` default method is `as.numeric()`", {
  expect_equal(cast_numeric(NULL), numeric(0))
  expect_equal(cast_numeric(as.difftime(5, units = "secs")), 5)
  expect_equal(cast_numeric(1 + 0i), 1)
})

test_that("`cast_numeric()` numeric and integer vectors are returned as is", {
  expect_identical(cast_numeric(c(1.5, NA)), c(1.5, NA))
  expect_identical(cast_numeric(1:3), 1:3)
  m <- matrix(c(1.5, 2), 1L)
  expect_identical(cast_numeric(m), m)
})
