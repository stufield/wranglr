# Setup ----
x <- c("seq.3474.19", "seq.5019.16")
# `seq_lookup()` is deprecated (see the tests at the end); the other tests
# check what it returns, so its warning is silenced there
seq_lookup_quiet <- function(...) suppressWarnings(seq_lookup(...))

# Testing ----
test_that("`seq_lookup()` returns correct tibble when names are passed", {
  tbl <- seq_lookup_quiet(x, annotations_v4.1)
  expect_s3_class(tbl, "tbl_df")
  expect_equal(dim(tbl), c(2, 9L))
  expect_named(tbl, c("seq", "SeqId", "EntrezGeneSymbol", "Target",
                      "TargetFullName", "Dilution", "UniProt", "List", "Reason"))
  expect_equal(tbl$seq, x)
  expect_equal(tbl$SeqId, c("3474-19", "5019-16"))
  expect_equal(tbl$Target, c("Thrombospondin-1", "PGP9.5"))
  expect_equal(tbl$UniProt, c("P07996", "P09936"))
  expect_equal(tbl$EntrezGeneSymbol, c("THBS1", "UCHL1"))
})

test_that("`seq_lookup()` returns correct tibble with `tbl` is passed", {
  anno <- attr(sample_df, "anno")
  tbl  <- seq_lookup_quiet(x, anno)
  expect_equal(dim(tbl), c(2, 5L))
  expect_equal(tbl$seq, x)
  expect_equal(tbl$SeqId, c("3474-19", "5019-16"))
  expect_equal(tbl$Target, c("Thrombospondin-1", "PGP9.5"))
  expect_equal(tbl$EntrezGeneSymbol, c("THBS1", "UCHL1"))
})

test_that("`seq_lookup()` returns correct tibble when SeqIds are passed", {
  x2  <- sub("^seq\\.", "", x) |> sub(pattern = "\\.", replacement = "-")
  tbl <- seq_lookup_quiet(x2, annotations_v4.1)
  expect_equal(dim(tbl), c(2, 9L))
  expect_equal(tbl$seq, x2)
  expect_equal(tbl$SeqId, x2)
  expect_equal(tbl$Target, c("Thrombospondin-1", "PGP9.5"))
  expect_equal(tbl$UniProt, c("P07996", "P09936"))
  expect_equal(tbl$EntrezGeneSymbol, c("THBS1", "UCHL1"))
})

test_that("NAs are properly generated for missing features with long seq passed", {
  seqs <- grep("^seq\\.", names(sample_df), value = TRUE)
  tbl <- seq_lookup_quiet(seqs, annotations_v4.1)
  expect_equal(dim(tbl), c(length(seqs), 9L))
  expect_equal(sum(is.na(tbl$Target)), 86)
})

# Deprecation ----
test_that("all functions of the `anno` family are deprecated, but still work", {
  withr::local_options(list(signal.quiet = TRUE))
  msg <- "was deprecated in `wranglr` '0.0.4'"
  expect_warning(a <- get_anno(), msg, class = "deprecatedWarning", fixed = TRUE)
  expect_s3_class(a, "tbl_df")
  expect_warning(g <- grep_anno("^THBS1$"), msg, class = "deprecatedWarning",
                 fixed = TRUE)
  expect_equal(g$EntrezGeneSymbol, "THBS1")
  expect_warning(s <- seq_lookup(x), msg, class = "deprecatedWarning", fixed = TRUE)
  expect_equal(s$EntrezGeneSymbol, c("THBS1", "UCHL1"))
  expect_warning(q <- seqify(x), msg, class = "deprecatedWarning", fixed = TRUE)
  expect_s3_class(q, "wranglr_seq")
})

test_that("each warning names the function the user called", {
  withr::local_options(list(signal.quiet = TRUE))
  for ( fn in c("get_anno", "grep_anno", "seq_lookup", "seqify") ) {
    args <- switch(fn, get_anno = list(), grep_anno = list("x"), list(x))
    w <- tryCatch(do.call(fn, args), warning = function(w) w)
    expect_s3_class(w, "deprecatedWarning")
    expect_match(conditionMessage(w), sprintf("`%s()`", fn), fixed = TRUE)
    expect_equal(as.character(conditionCall(w)[[1L]]), fn)
  }
})

test_that("printing a `wranglr_seq` does not warn again", {
  withr::local_options(list(signal.quiet = TRUE))
  q <- suppressWarnings(seqify(x))
  expect_no_warning(out <- capture.output(res <- print(q)))
  expect_identical(res, q)
  expect_true(any(grepl("seq.3474.19", out, fixed = TRUE)))
})

test_that("`deprecate_fn()` builds a classed warning with the version", {
  f <- function() deprecate_fn("foo", since = "9.9.9")
  w <- tryCatch(f(), warning = function(w) w)
  expect_s3_class(w, "deprecatedWarning")
  expect_equal(
    conditionMessage(w),
    "`foo()` was deprecated in `wranglr` '9.9.9' and will be removed in a future version."
  )
})

test_that("`defunct_fn()` builds a classed error with the version", {
  g <- function() defunct_fn("foo", since = "9.9.9")
  e <- tryCatch(g(), error = function(e) e)
  expect_s3_class(e, "defunctError")
  expect_equal(
    conditionMessage(e),
    "`foo()` was deprecated in `wranglr` '9.9.9' and is now defunct."
  )
  expect_equal(as.character(conditionCall(e)[[1L]]), "g")
})
