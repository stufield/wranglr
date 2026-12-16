# Setup ---------
df    <- head(simdata, 25L)
train <- withr::with_seed(1, sample_n(df, 15))
new   <- withr::with_seed(2, sample_n(df, 15))
intersect(train$SampleId, new$SampleId)    # there are some overlapping
dfs   <- match_samples(train, new)


# Testing --------
test_that("`match_samples()` has expected output", {
  out_og <- match_samples(train, new, idcol = "SampleId")

  # sanity check
  expect_named(out_og, c("train", "new"))
  expect_equal(out_og$train$SampleId,
               c("001", "002", "006", "011", "016", "022", "023"))
  expect_equal(out_og$new$SampleId,
               c("001", "002", "006", "011", "016", "022", "023"))
  expect_equal(out_og$train, new[c(12L, 10L, 3L, 11L, 15L, 14L, 4L), ])
  expect_equal(out_og$new, train[c(4L, 5L, 13L, 6L, 11L, 9L, 15L), ])


  # check dataframe input
  expected <- lapply(out_og, as.data.frame)
  out_df <- match_samples(as.data.frame(train), as.data.frame(new))
  expect_equal(out_df, expected, ignore_attr = TRUE) # names differ

  # check mixture of `data.frame` and `soma_adat`
  foo <- as.data.frame(train)
  expect_equal(match_samples(foo, new),
               list(foo = expected$train, new = out_og$new))
  foo <- as.data.frame(new)
  expect_equal(match_samples(train, foo),
               list(train = out_og$train, foo = expected$new))
})

test_that("`match_samples()` works with different sample ID inputs", {
  # use a different sample ID column
  train$id       <- train$SampleId
  new$id         <- new$SampleId
  train$SampleId <- new$SampleId <- NULL

  out_diffid <- match_samples(train, new, idcol = "id")
  expect_equal(out_diffid$train$id,
               c("001", "002", "006", "011", "016", "022", "023"))
  expect_equal(out_diffid$new$id,
               c("001", "002", "006", "011", "016", "022", "023"))
})

test_that("`match_samples()` throws errors/warnings as appropriate", {
  # no samples in common
  train_diffid <- mutate(train, SampleId = paste0("a", SampleId))

  expect_error(
    match_samples(train_diffid, new),
    "`train_diffid` and `new` have no samples in common")

  # if dfs are not named, error still is legible
  expect_error(
    match_samples(data.frame(SampleId = 1:50), data.frame(SampleId = 51:100)),
    "`data.frame(SampleId = 51:100)` have no samples in common", fixed = TRUE)

  # if not data.frame
  expect_error(
    match_samples(1:50, data.frame(a = 1)),
    "`x` must be a `data.frame`"
  )

  expect_error(
    match_samples(data.frame(a = 1), 25:76),
    "`y` must be a `data.frame`"
  )

  # if `idcol` does not exist in either df
  #   expect an error (1)
  expect_error(
    match_samples(train, new, idcol = "foo_id"),
    "`idcol` must be a variable in `x`"
  )

  # duplicated sample IDs
  expect_error(
    match_samples(bind_rows(train, train), new),
    "Duplicate sample IDs exist"
  )
})

test_that("`match_samples()` works if the data have columns named `x` or `y`", {
  # a column named like an argument masked it inside `filter()`
  a <- data.frame(SampleId = c("s3", "s1", "s2"), x = 1:3, y = 7:9)
  b <- data.frame(SampleId = c("s2", "s3", "s4"), x = 4:6, y = 1:3)
  out <- match_samples(a, b)
  expect_equal(out$a$SampleId, c("s2", "s3"))
  expect_equal(out$b$SampleId, c("s2", "s3"))
  expect_equal(out$a$x, c(3L, 1L))     # values of `a`, sorted by id
  expect_equal(out$b$x, c(4L, 5L))
})

test_that("`match_samples()` works if `idcol` is not a syntactic name", {
  # `str2lang("Sample Id")` is a syntax error
  a <- data.frame(`Sample Id` = c("s2", "s1"), v = 1:2, check.names = FALSE)
  b <- data.frame(`Sample Id` = c("s1", "s2"), w = 3:4, check.names = FALSE)
  out <- match_samples(a, b, idcol = "Sample Id")
  expect_equal(out$a[["Sample Id"]], c("s1", "s2"))
  expect_equal(out$a$v, c(2L, 1L))
  expect_equal(out$b$w, c(3L, 4L))
})

test_that("`match_samples()` row names follow the matched samples", {
  a <- data.frame(SampleId = c("s3", "s1", "s2"), v = 1:3,
                  row.names = c("r3", "r1", "r2"))
  b <- data.frame(SampleId = c("s2", "s3"), w = 1:2)
  expect_equal(rownames(match_samples(a, b)$a), c("r2", "r3"))
})

test_that("`match_samples()` errors for no overlap, duplicates, and bad input", {
  a <- data.frame(SampleId = c("s1", "s2"))
  b <- data.frame(SampleId = c("s3", "s4"))
  expect_error(match_samples(a, b), "have no samples in common", fixed = TRUE)
  dup <- data.frame(SampleId = c("s1", "s1", "s2"))
  expect_error(match_samples(dup, a), "Duplicate sample IDs", fixed = TRUE)
  expect_error(match_samples(a, b, idcol = "nope"), "`idcol` must be a variable",
               fixed = TRUE)
  expect_error(match_samples(1:3, a), "`x` must be a `data.frame`.", fixed = TRUE)
})
