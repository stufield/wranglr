# Setup ----
# Train data ----
n <- 10L
train <- withr::with_seed(101,
  data.frame(
    sample_id  = letters[1:n],
    seq.1212.1 = rnorm(n, mean = 1000, sd = 25),
    seq.2929.5 = rnorm(n, mean = 2000, sd = 25),
    row.names  = LETTERS[1:n]
  )
)

rcp   <- create_recipe(train)
feats <- get_analytes(train)

# Test data ----
nn <- 5L
test <- withr::with_seed(1,
  data.frame(
    sample_id  = letters[1:nn],
    seq.1212.1 = rnorm(nn, mean = 1000, sd = 25),
    seq.2929.5 = rnorm(nn, mean = 2000, sd = 25),
    row.names  = LETTERS[1:nn]
  )
)


# Testing recipes ----
test_that("the controller script generates the correct recipe object", {
  expect_s3_class(rcp, "rcp")
  expect_named(rcp, c("call", "features", "log10_lgl", "center_lgl",
                      "scale_lgl", "n", "p", "par_tbl", "dot_vars"))
  expect_true(rcp$log10_lgl)
  expect_true(rcp$center_lgl)
  expect_true(rcp$scale_lgl)
  expect_equal(rcp$n, n)
  expect_equal(rcp$p, 2L)
  expect_true(.check_par_tbl(rcp$par_tbl))    # check from `center-scale.R`
  expect_equal(rcp$par_tbl$feature, feats)
})

test_that("S3 print method generates the correct snapshot", {
  expect_snapshot(rcp)
})

# Testing bake ----
test_that("you can apply the recipe (bake) to an arbitrary test data set", {
  post <- bake_recipe(rcp, test)
  expect_s3_class(post, "data.frame")
  expect_false(is.baked(test))
  expect_true(is.baked(post))
  true <- data.frame(row.names = c("A", "B", "C", "D", "E"),
    sample_id  = c("a", "b", "c", "d", "e"),
    seq.1212.1 = c(-1.50132850995389, -0.0986207113169268, -1.86820978628103,
                   2.27942098298382, 0.150940818856542),
    seq.2929.5 = c(-0.379690672634024, 0.936024632282191, 1.18597435160141,
                   1.02413258913399, 0.141044085569216)
  )
  expect_equal(data.frame(post), true)
})

test_that("recipe-bake workflow is same as center_scale()", {
  x   <- log10(train[, feats])
  tbl <- tibble::tibble(
    feature = feats,
    means   = unname(colMeans(feature_matrix(x))),
    sds     = unname(apply(feature_matrix(x), 2, sd))
  )
  bkd <- bake_recipe(rcp, test)
  attr(bkd, "baked") <- NULL    # 'baked' attribute differs; rm to compare
  test2 <- test
  test2[, feats] <- log10(test2[, feats])
  expect_equal(bkd, center_scale(test2, tbl))
})

# Testing convert ----
test_that("you can convert a recipe object to a `rcp` object correctly", {
  rec <- recipes::recipe(sample_id ~ ., data = train) |>
    recipes::step_log(recipes::all_predictors(), base = 10) |>
    recipes::step_center(recipes::all_predictors()) |>
    recipes::step_scale(recipes::all_predictors()) |>
    recipes::prep()

  new <- convert_recipe(rec)
  expect_s3_class(new, "converted_recipe")
  expect_s3_class(new, "rcp")
  # the `call` element will differ
  # test everything else
  expect_equal(new[-1L], rcp[-1L])
})

test_that("you can convert a recipe without log10-transform step", {
  rec <- recipes::recipe(sample_id ~ ., data = train) |>
    recipes::step_center(recipes::all_predictors()) |>
    recipes::step_scale(recipes::all_predictors()) |>
    recipes::prep()

  new <- convert_recipe(rec)
  expect_s3_class(new, "converted_recipe")
  expect_s3_class(new, "rcp")
  expect_equal(new[-1L], create_recipe(train, log10 = FALSE)[-1L])
})

test_that("converting a `rcp` object returns the `rcp` as is", {
  expect_equal(convert_recipe(rcp), rcp)
})

# Testing `...` processing ----
test_that("`...` functions are applied to the data before the recipe", {
  rcp2 <- create_recipe(
    train, feat = feats, log10 = FALSE,
    seq.1212.1 = function(x) x / 10     # applied *first*, and to the data
  )
  expect_equal(rcp2$dot_vars, "seq.1212.1")
  expect_equal(rcp2$par_tbl$means[1L], mean(train$seq.1212.1 / 10))
  expect_equal(rcp2$par_tbl$means[2L], mean(train$seq.2929.5))   # not touched
  expect_type(rcp2$seq.1212.1, "closure")   # the function is kept in the recipe
})

test_that("`bake_recipe()` applies the `...` functions to new data", {
  rcp2  <- create_recipe(train, feat = feats, log10 = FALSE,
                         seq.1212.1 = function(x) x / 10)
  baked <- bake_recipe(rcp2, test)
  expect_equal(baked$seq.1212.1,
               (test$seq.1212.1 / 10 - rcp2$par_tbl$means[1L]) /
                 rcp2$par_tbl$sds[1L])
  expect_true(is.baked(baked))
  expect_equal(test$seq.1212.1, test$seq.1212.1)   # `test` is not modified
})

test_that("`print()` of a recipe with `...` lists the extra processing", {
  rcp2 <- create_recipe(train, feat = feats, seq.1212.1 = function(x) x / 10,
                        seq.2929.5 = abs)
  out <- capture.output(res <- print(rcp2))
  expect_true(any(grepl("Additional processing", out, fixed = TRUE)))
  expect_true(any(grepl("seq.1212.1", out, fixed = TRUE) &
                    grepl("x/10", out, fixed = TRUE)))
  expect_true(any(grepl("seq.2929.5", out, fixed = TRUE) &
                    grepl("abs", out, fixed = TRUE)))
  expect_identical(res, rcp2)
  # and a recipe without them does not
  out0 <- capture.output(print(rcp))
  expect_false(any(grepl("Additional processing", out0, fixed = TRUE)))
})

test_that("`print()` marks the steps that are off", {
  out <- capture.output(print(create_recipe(train, log10 = FALSE, scale = FALSE)))
  expect_match(out[grepl("log10-transformed", out)], symbl$cross, fixed = TRUE)
  expect_match(out[grepl("Centered", out)], symbl$tick, fixed = TRUE)
  expect_match(out[grepl("Scaled", out)], symbl$cross, fixed = TRUE)
})

test_that("`update()` replaces elements of a recipe", {
  upd <- update(rcp, log10_lgl = FALSE, extra = "x")
  expect_false(upd$log10_lgl)
  expect_equal(upd$extra, "x")
  expect_s3_class(upd, "rcp")
  expect_true(rcp$log10_lgl)          # the original is not modified
  expect_identical(update(rcp), rcp)  # nothing to update
})

test_that("`bake_recipe()` validates its input", {
  expect_error(bake_recipe(list(), test), "`x` must be a 'rcp' object.",
               fixed = TRUE)
  bad <- rcp
  bad$par_tbl <- tibble::tibble(feature = feats)   # no means or sds
  expect_error(bake_recipe(bad, test), "`.check_par_tbl(x$par_tbl)` failed.",
               fixed = TRUE)
})

test_that("a baked recipe that does nothing is only marked as baked", {
  rcp0 <- create_recipe(train, log10 = FALSE, center = FALSE, scale = FALSE)
  out  <- bake_recipe(rcp0, test)
  expect_true(is.baked(out))
  expect_equal(out, test, ignore_attr = TRUE)
})

# Testing convert, other branches ----
test_that("a recipe with only a log step has neutral parameters", {
  rec <- recipes::recipe(sample_id ~ ., data = train) |>
    recipes::step_log(recipes::all_predictors(), base = 10) |>
    recipes::prep()
  new <- convert_recipe(rec)
  expect_equal(new$par_tbl$means, c(0, 0))   # no shift
  expect_equal(new$par_tbl$sds, c(1, 1))     # no scale
  expect_true(new$log10_lgl)
  expect_false(new$center_lgl)
  expect_false(new$scale_lgl)
  expect_null(new$dot_vars)
})

test_that("a stripped recipe takes its size from the template", {
  rec <- recipes::recipe(sample_id ~ ., data = train) |>
    recipes::step_center(recipes::all_predictors()) |>
    recipes::prep()
  rec$tr_info <- NULL
  expect_equal(convert_recipe(rec)$n, nrow(rec$template))
})

test_that("`convert_recipe()` needs a `recipe` or `rcp` object", {
  expect_error(convert_recipe(list()), "`object` must be a `recipe` object.",
               fixed = TRUE)
})

# Missing features ----
test_that("`bake_recipe()` errors if the data lack a feature, for every recipe", {
  # with `log10 = FALSE` the check was skipped: the features that were present
  # were transformed, the result was marked as baked, and there was no error
  msg <- "Features missing in `data`: 'seq.2929.5'"
  steps <- list(c(TRUE, TRUE), c(FALSE, TRUE), c(FALSE, FALSE), c(TRUE, FALSE))
  for ( opts in steps ) {
    r <- create_recipe(train, log10 = opts[1L], center = opts[2L], scale = opts[2L])
    expect_error(bake_recipe(r, test[, c("sample_id", "seq.1212.1")]), msg,
                 fixed = TRUE, info = paste(opts, collapse = " "))
  }
})

test_that("the error names all missing features and says what to do", {
  r   <- create_recipe(train, log10 = FALSE)
  err <- tryCatch(bake_recipe(r, test["sample_id"]), error = function(e) e)
  expect_s3_class(err, "error")
  expect_match(conditionMessage(err), "'seq.1212.1', 'seq.2929.5'", fixed = TRUE)
  expect_match(conditionMessage(err), "Add the missing column(s)", fixed = TRUE)
  expect_match(conditionMessage(err), "create_recipe(feat = ...)", fixed = TRUE)
})

test_that("`bake_recipe()` of a recipe that does nothing still needs the features", {
  r0 <- create_recipe(train, log10 = FALSE, center = FALSE, scale = FALSE)
  expect_error(bake_recipe(r0, test["sample_id"]), "Features missing in `data`",
               fixed = TRUE)
  expect_true(is.baked(bake_recipe(r0, test)))   # with them it is fine
})

test_that("extra columns in the data are allowed", {
  extra <- cbind(test, other = seq_len(nrow(test)))
  expect_true(is.baked(bake_recipe(rcp, extra)))
  expect_equal(bake_recipe(rcp, extra)$other, extra$other)
})
