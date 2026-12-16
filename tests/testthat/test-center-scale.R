# Setup -------
data <- withr::with_seed(101,
  data.frame(
    sample_id  = letters[1:10L],
    seq.1212.1 = rnorm(10, mean = 1000, sd = 25),
    seq.2929.5 = rnorm(10, mean = 2000, sd = 25),
    foo        = runif(10),
    row.names  = LETTERS[1:10L]
  ))
cs    <- center_scale(data)
feats <- c("seq.1212.1", "seq.2929.5", "foo")


# Testing -----
test_that("`center_scale()` unit test default feat (all numerics)", {
  expect_s3_class(cs, "cs_trans")
  expect_equal(dim(cs), dim(data))
  expect_equal(names(cs), names(data))
  expect_equal(sum(apply(cs[, feats], 2, mean)), 0)
  expect_equal(sum(apply(cs[, feats], 2, sd)), 3L)
  true <- data.frame(
    row.names = c("A", "B", "C", "D", "E", "F", "G", "H", "I", "J"),
    sample_id = c("a", "b", "c", "d", "e", "f", "g", "h", "i", "j"),
    seq.1212.1 = c(-0.977197379628999, 0.526044573089033, -1.57423000209291,
                   -0.0524991531439502, 0.112472350734023, 1.58953153413111,
                   0.639541693501632, -0.612205481016907, 1.14987222264402,
                   -0.801330358217071),
    seq.2929.5 = c(0.973886756009156, -0.358023641538001, 1.88243707874783,
                   -1.0353988713188, 0.204622779130862, 0.248316515051412,
                   -0.41337520385741, 0.502143462226928, -0.381032990343438,
                   -1.62357588410858),
    foo = c(-0.03940475, -0.01465367, 1.09723484, -0.39533930,
            -0.18109608, -0.74313126, -1.30734307, 1.63006664,
            1.13563414, -1.18196748)
  )
  expect_equal(cs, true, ignore_attr = TRUE)

  # attributes are correctly attached
  atts <- attributes(cs)
  expect_named(atts, c("names", "row.names", "class",
                       "par_tbl", "center_lgl", "scale_lgl"))
  expect_s3_class(atts$par_tbl, "tbl_df")
  expect_true(.check_par_tbl(atts$par_tbl))
  expect_equal(data.frame(atts$par_tbl),
               data.frame(
                 feature = feats,
                 means   = c(1006.1260023766, 1989.0081268909, 0.446254),
                 sds     = c(14.610062344689, 24.800702373110, 0.2865708)
               )
  )

  # ensure rownames aren't stripped
  expect_equal(rownames(cs), rownames(data))

  # Check against standard 'base' scale() function
  sc <- scale(data[, feats])
  expect_equal(data.frame(cs[, feats]), data.frame(sc))
})


test_that("`center_scale()` unit test when `feats` param is passed (subset)", {
  feats <- get_analytes(data)
  cs2   <- center_scale(data, feat = feats)
  expect_equal(cs2$foo, data$foo)   # should be unchanged
  atts <- attributes(cs2)
  expect_named(atts, c("names", "row.names", "class",
                       "par_tbl", "center_lgl", "scale_lgl"))
  expect_s3_class(atts$par_tbl, "tbl_df")
  expect_true(.check_par_tbl(atts$par_tbl))
  expect_equal(data.frame(atts$par_tbl),
               data.frame(
                 feature = feats,
                 means   = c(1006.1260023766, 1989.0081268909),
                 sds     = c(14.610062344689, 24.800702373110)
               )
  )
})

test_that("`undo_center_scale()` generates correct values", {
  # check that `undo_center_scale()` reverses the center/scaling; back to `data`
  undo <- undo_center_scale(cs)
  expect_s3_class(undo, class(data))
  expect_equal(undo, data, ignore_attr = TRUE)   # class will differ; `cs_trans`

  # test that `scaled` element removed; cannot double-undo
  expect_error(
    undo_center_scale(undo),
    "Must perform `undo` on previously center/scaled data."
  )
})

test_that("`center_scale()` generates error for other S3 methods", {
  # tibble
  x <- center_scale(tibble::as_tibble(data))
  expect_s3_class(x, "tbl_df")
  expect_equal(attributes(x)$scaled, attributes(cs)$scaled)
  expect_equal(x, data.frame(cs), ignore_attr = TRUE)

  # matrix
  expect_error(
    center_scale(as.matrix(data[, feats])),
    "The `matrix` method needs work. Please try again later."
  )

  # default
  expect_error(
    center_scale(1:10L),
    "No S3 method could be found for class: 'integer'"
  )
  expect_error(
    center_scale(1.5),
    "No S3 method could be found for class: 'numeric'"
  )
  expect_error(
    center_scale(letters),
    "No S3 method could be found for class: 'character'"
  )
  expect_error(
    center_scale(data, center = FALSE, scale = FALSE),
    "At least 1 of 'center' or 'scale' must be `TRUE`."
  )
})

test_that("`is_center_scaled()` unit test", {
  expect_true(is_center_scaled(cs))
  expect_false(is_center_scaled(data))
})

# center only / scale only ----
test_that("`center_scale()` of only one step is undone by `undo_center_scale()`", {
  # both columns of `par_tbl` were reset to 0 and 1 if either step was off,
  # including the one just applied, so the undo did nothing
  for ( opt in list(c(TRUE, FALSE), c(FALSE, TRUE), c(TRUE, TRUE)) ) {
    cs1  <- center_scale(data, feat = feats, center = opt[1L], scale = opt[2L])
    undo <- undo_center_scale(cs1)
    expect_equal(undo, data, ignore_attr = TRUE, info = paste(opt, collapse = " "))
  }
})

test_that("`center_scale()` centering only subtracts the means", {
  cs1 <- center_scale(data, feat = feats, center = TRUE, scale = FALSE)
  expect_equal(unname(colMeans(cs1[, feats])), rep(0, 3L), tolerance = 1e-10)
  expect_equal(cs1$seq.1212.1, data$seq.1212.1 - mean(data$seq.1212.1))
  # the spread is untouched
  expect_equal(sd(cs1$seq.1212.1), sd(data$seq.1212.1))
})

test_that("`center_scale()` scaling only divides by the sds", {
  cs1 <- center_scale(data, feat = feats, center = FALSE, scale = TRUE)
  expect_equal(cs1$seq.1212.1, data$seq.1212.1 / sd(data$seq.1212.1))
  expect_equal(sd(cs1$seq.1212.1), 1)
})

test_that("only the step that is *not* applied is neutral in `par_tbl`", {
  tbl <- attr(center_scale(data, feat = feats, scale = FALSE), "par_tbl")
  expect_equal(tbl$sds, rep(1, 3L))                       # not applied
  expect_equal(tbl$means, unname(colMeans(data[, feats])))   # applied; kept
  tbl <- attr(center_scale(data, feat = feats, center = FALSE), "par_tbl")
  expect_equal(tbl$means, rep(0, 3L))                      # not applied
  expect_equal(tbl$sds, unname(apply(data[, feats], 2L, sd)))
})

test_that("a user `par_tbl` with only the column that is used works", {
  pt <- tibble::tibble(feature = feats[1:2], means = c(1000, 2000))
  out <- center_scale(data, par_tbl = pt, scale = FALSE)
  expect_equal(out$seq.1212.1, data$seq.1212.1 - 1000)
  expect_equal(attr(out, "par_tbl")$sds, c(1, 1))
  pt2 <- tibble::tibble(feature = feats[1:2], sds = c(10, 20))
  out <- center_scale(data, par_tbl = pt2, center = FALSE)
  expect_equal(out$seq.2929.5, data$seq.2929.5 / 20)
})

test_that("a baked recipe with only centering can be undone", {
  rcp   <- create_recipe(data, feat = feats[1:2], log10 = FALSE, scale = FALSE)
  baked <- bake_recipe(rcp, data)
  expect_equal(baked$seq.1212.1, data$seq.1212.1 - mean(data$seq.1212.1))
  expect_equal(undo_center_scale(baked), data, ignore_attr = TRUE)
})

# a single feature ----
test_that("`feature_matrix()` of one feature is a 1-column named matrix", {
  # a data frame subset dropped to a vector: no column name
  m <- feature_matrix(data, "foo")
  expect_true(is.matrix(m))
  expect_equal(dim(m), c(10L, 1L))
  expect_equal(colnames(m), "foo")
  expect_equal(rownames(m), rownames(data))
  # also when the only numeric column is picked by default
  m2 <- feature_matrix(data[, c("sample_id", "foo")])
  expect_equal(colnames(m2), "foo")
})

test_that("`feature_matrix()` default is all numeric columns", {
  m <- feature_matrix(data)
  expect_equal(colnames(m), feats)
  expect_equal(feature_matrix(data, feats[1:2]), m[, 1:2])
})

test_that("a parameter table of one feature has its `feature` column", {
  tbl <- .genParTbl(data, "foo")
  expect_equal(tbl$feature, "foo")
  expect_equal(tbl$means, mean(data$foo))
  expect_equal(tbl$sds, sd(data$foo))
})

test_that("`center_scale()` works for one feature, and is undone", {
  # it failed: "All elements of `.l` must be of equal length."
  cs1 <- center_scale(data, feat = "seq.1212.1")
  expect_equal(cs1$seq.1212.1, as.vector(scale(data$seq.1212.1)))
  expect_equal(cs1$seq.2929.5, data$seq.2929.5)     # other columns untouched
  expect_equal(attr(cs1, "par_tbl")$feature, "seq.1212.1")
  expect_equal(undo_center_scale(cs1), data, ignore_attr = TRUE)
  # a tibble too
  ct <- center_scale(tibble::as_tibble(data), feat = "foo")
  expect_s3_class(ct, "tbl_df")
  expect_equal(ct$foo, as.vector(scale(data$foo)))
})

test_that("a recipe of one feature is created and baked", {
  rcp <- create_recipe(data, feat = "seq.1212.1", log10 = FALSE)
  expect_equal(rcp$par_tbl$feature, "seq.1212.1")
  expect_equal(rcp$p, 1L)
  baked <- bake_recipe(rcp, data)
  expect_equal(baked$seq.1212.1, as.vector(scale(data$seq.1212.1)))
})

# errors and checks ----
test_that("`center_scale()` errors for a bad `par_tbl`", {
  msg <- "Please check the `par_tbl` passed to `center_scale()`."
  expect_error(center_scale(data, par_tbl = data.frame(feature = "foo")), msg,
               fixed = TRUE)                                 # not a tibble
  expect_error(center_scale(data, par_tbl = tibble::tibble(means = 1)), msg,
               fixed = TRUE)                                 # no `feature`
  expect_error(center_scale(data, par_tbl = tibble::tibble(feature = "foo")), msg,
               fixed = TRUE)                                 # no means or sds
  expect_error(
    center_scale(data, par_tbl = tibble::tibble(feature = "foo", means = "a")),
    msg, fixed = TRUE                                        # not a double
  )
})

test_that("`.check_par_tbl()` accepts means or sds, as a tibble with `feature`", {
  expect_true(.check_par_tbl(tibble::tibble(feature = "a", means = 1)))
  expect_true(.check_par_tbl(tibble::tibble(feature = "a", sds = 1)))
  expect_true(.check_par_tbl(tibble::tibble(feature = "a", means = 1, sds = 2)))
  expect_false(.check_par_tbl(tibble::tibble(feature = "a", means = 1L)))
  expect_false(.check_par_tbl(NULL))
})

test_that("`center_scale()` has no method for other classes", {
  expect_error(center_scale(1:3), "No S3 method could be found for class",
               fixed = TRUE)
  expect_error(center_scale(list(1)), "'list'", fixed = TRUE)
})

test_that("`center_scale()` needs at least one of `center` and `scale`", {
  expect_error(center_scale(data, feat = feats, center = FALSE, scale = FALSE),
               "At least 1 of 'center' or 'scale' must be `TRUE`.", fixed = TRUE)
})

test_that("`is_center_scaled()` checks the class and a valid `par_tbl`", {
  expect_true(is_center_scaled(cs))
  expect_false(is_center_scaled(data))
  bad <- cs
  attr(bad, "par_tbl") <- NULL
  expect_false(is_center_scaled(bad))
  attr(bad, "par_tbl") <- tibble::tibble(feature = "x")   # invalid
  expect_false(is_center_scaled(bad))
})

test_that("`undo_center_scale()` errors if the stored flags are inconsistent", {
  bad <- cs
  attr(bad, "center_lgl") <- FALSE
  attr(bad, "scale_lgl")  <- FALSE
  expect_error(undo_center_scale(bad), "The `par_tbl` attribute is wrong",
               fixed = TRUE)
  expect_error(undo_center_scale(data), "Must perform `undo` on previously",
               fixed = TRUE)
})

test_that("`center_scale()` accepts a `par_tbl` in a different order", {
  tbl <- attr(cs, "par_tbl")
  rev_tbl <- tbl[rev(seq_len(nrow(tbl))), ]
  expect_equal(center_scale(data, par_tbl = rev_tbl), center_scale(data, par_tbl = tbl),
               ignore_attr = "par_tbl")
})

# feature_matrix(): soma_adat ----
test_that("`feature_matrix()` of a `soma_adat` takes the analytes only", {
  adat <- structure(
    data.frame(id = c("a", "b"), seq.1212.1 = c(1.5, 2.5), seq.2929.5 = c(3, 4),
               foo = c(9, 9)),
    class = c("soma_adat", "data.frame")
  )
  m <- feature_matrix(adat)
  expect_true(is.matrix(m))
  expect_equal(colnames(m), c("seq.1212.1", "seq.2929.5"))   # not `foo`
  expect_equal(unname(m[, 1L]), c(1.5, 2.5))
})
