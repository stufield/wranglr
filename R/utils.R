
.code <- function(x) {
  paste0("\033[90m", encodeString(x, quote = "`"), "\033[39m")
}

get_seq <- function(x) sub("\\.", "-", sub("^seq\\.", "", x))
is_seq <- getFromNamespace("is_seq", "helpr")
get_analytes <- getFromNamespace("get_analytes", "helpr")
get_meta <- getFromNamespace("get_meta", "helpr")

# A wrapper so tests can mock it. `interactive()` itself can't be mocked: the
# byte-compiler inlines it in an installed package, so a mock of
# `base::interactive()` works under `devtools::test()` but is ignored in
# `R CMD check` and `covr`.
is_interactive <- function() {
  interactive()
}


# Deprecation without the \pkg{lifecycle} ----
#   - build the same conditions as base R `.Deprecated()` / `.Defunct()`
#     (classes `deprecatedWarning` and `defunctError`
#   - users and tests can catch them by class
#   - report the call of the *user-facing* function.
#   - `.Deprecated()` reports its own caller, e.g. `deprecate_fn("seq_lookup")`
deprecate_fn <- function(fn, since = "0.0.4") {
  msg <- paste(
    sprintf("`%s()` was deprecated in `wranglr`", fn),
    value(since), "and will be removed in a future version."
  )
  warning(
    warningCondition(msg, class = "deprecatedWarning", call = sys.call(-1L))
  )
}

defunct_fn <- function(fn, since) {
  msg <- paste(
    sprintf("`%s()` was deprecated in `wranglr`", fn),
    value(since), "and is now defunct."
  )
  stop(errorCondition(msg, class = "defunctError", call = sys.call(-1L)))
}
