
# Setup ----
df <- data.frame(
  id         = 1:6,
  grp        = factor(c("a", "a", "a", "b", "b", "c")),
  sex        = factor(c("F", "M", "F", "M", "F", "M")),
  seq.1212.1 = c(1.1, 2.2, 3.3, 4.4, 5.5, 6.6),
  chr        = letters[1:6]
)

# Testing ----
test_that("`refactor_data()` drops unused levels of factor meta data", {
  sub <- df[df$grp != "c", ]
  expect_equal(levels(sub$grp), c("a", "b", "c"))   # "c" is a ghost level
  out <- refactor_data(sub)
  expect_equal(levels(out$grp), c("a", "b"))
  expect_equal(levels(out$sex), c("F", "M"))        # all used; unchanged
})

test_that("`refactor_data()` changes nothing else", {
  sub <- df[df$grp != "c", ]
  out <- refactor_data(sub)
  expect_equal(out$grp, droplevels(sub$grp))
  expect_equal(out[, setdiff(names(sub), "grp")], sub[, setdiff(names(sub), "grp")])
  expect_equal(rownames(out), rownames(sub))
  expect_equal(class(out), class(sub))
  # nothing to drop: identical
  expect_identical(refactor_data(df), df)
})

test_that("`refactor_data()` works for a tibble, and with no factors", {
  tb  <- tibble::as_tibble(df[df$grp != "c", ])
  out <- refactor_data(tb)
  expect_s3_class(out, "tbl_df")
  expect_equal(levels(out$grp), c("a", "b"))
  nofac <- df[, c("id", "seq.1212.1", "chr")]
  expect_identical(refactor_data(nofac), nofac)
})

test_that("a factor *analyte* column is left alone (only meta data are dropped)", {
  d <- data.frame(grp = factor("a"),
                  seq.1212.1 = factor("x", levels = c("x", "y")))
  out <- refactor_data(d)
  expect_equal(levels(out$seq.1212.1), c("x", "y"))
})

test_that("it reports the dropped levels in an interactive session only", {
  withr::local_options(list(signal.quiet = FALSE))
  sub <- df[df$grp != "c", ]
  testthat::local_mocked_bindings(is_interactive = function() TRUE)
  out <- capture.output(invisible(refactor_data(sub)))
  expect_true(any(grepl("Dropping levels", out, fixed = TRUE)))
  expect_true(any(grepl("'c'", out, fixed = TRUE)))
  expect_true(any(grepl("'grp'", out, fixed = TRUE)))
  testthat::local_mocked_bindings(is_interactive = function() FALSE)
  expect_length(capture.output(invisible(refactor_data(sub))), 0L)
})
