# Changelog

## wranglr (development version)

- 

## wranglr 0.0.4

### Breaking changes

- [`bake_recipe()`](https://stufield.github.io/wranglr/dev/reference/create_recipe.md)
  now errors if the data lack any feature of the recipe, for every
  recipe. The check was only made when `log10 = TRUE`; with
  `log10 = FALSE` the features that were present were transformed and
  the result was marked as baked, with no error. The error lists the
  missing features and says to add them to `data`, or to create a recipe
  with only the available features via `create_recipe(feat = ...)`.

- [`calc_cv()`](https://stufield.github.io/wranglr/dev/reference/calc_cv.md)
  now errors with a clear message unless `x` is a non-empty list of
  non-empty numeric vectors with at least 2 values in total. A plain
  vector was treated as groups of 1 value and gave an `Intra` of 0;
  other input failed in `*` or gave `NaN`. If you passed a vector, pass
  a list of vectors instead, e.g. `list(run1, run2)`.

- [`impute_median()`](https://stufield.github.io/wranglr/dev/reference/impute.md)
  for `character` and `factor` now draws values with the correct
  weights. The sampling weights were in a different order from the
  values, so a value making up 90% of the data was drawn about 10% of
  the time. It also no longer fails when there are more missing values
  than distinct values, and gives a clear error if every value is
  missing. Results for a given seed change. The help page now says these
  methods draw at random; it said they impute “the most common” value.
  Set a seed and re-run any analysis that imputed strings or factors.

- `impute_predictors()` is removed. It has been defunct, giving an error
  when called, since `0.0.3`. There is no replacement.

### Deprecated

- [`get_anno()`](https://stufield.github.io/wranglr/dev/reference/anno.md),
  [`grep_anno()`](https://stufield.github.io/wranglr/dev/reference/anno.md),
  [`seq_lookup()`](https://stufield.github.io/wranglr/dev/reference/anno.md),
  and
  [`seqify()`](https://stufield.github.io/wranglr/dev/reference/anno.md)
  (the `anno` family) are deprecated and will be removed in a future
  version. There is no replacement. They still work, but each call gives
  a deprecation warning (class `deprecatedWarning`). Printing a
  `wranglr_seq` object does not warn.

### Dependencies

- **lifecycle** was called at run time by `impute_predictors()` but was
  only in `Suggests`, so that function failed without it. The function
  is removed, so nothing calls **lifecycle** at run time. It stays in
  `Suggests` for the help page badges.
- **httr** is removed from `Suggests`; it was not used anywhere.
- **withr** is now in `Imports`;
  [`impute_missing()`](https://stufield.github.io/wranglr/dev/reference/impute.md)
  calls
  [`withr::with_seed()`](https://withr.r-lib.org/reference/with_seed.html)
  and failed when it was not installed. It is loaded on first use, not
  at [`library(wranglr)`](https://stufield.github.io/wranglr).

### Minor improvements and fixes

- [`analysis()`](https://stufield.github.io/wranglr/dev/reference/create_kfold.md)
  and
  [`assessment()`](https://stufield.github.io/wranglr/dev/reference/create_kfold.md)
  now return data frames for data with a single column; they returned
  vectors.
- [`bind_union()`](https://stufield.github.io/wranglr/dev/reference/bind.md)
  and
  [`bind_intersect()`](https://stufield.github.io/wranglr/dev/reference/bind.md)
  now work for a single data frame; it was split into its columns and
  gave “All `...` must be data frames!”.
- [`cast_numeric()`](https://stufield.github.io/wranglr/dev/reference/cast_numeric.md)
  no longer converts `Date` and `POSIXct` objects (or columns) to the
  number of days or seconds since 1970; they are returned unchanged. The
  data frame method now keeps the row names and other attributes, which
  it dropped.
- [`center_scale()`](https://stufield.github.io/wranglr/dev/reference/center_scale.md),
  [`undo_center_scale()`](https://stufield.github.io/wranglr/dev/reference/center_scale.md),
  [`create_recipe()`](https://stufield.github.io/wranglr/dev/reference/create_recipe.md),
  and
  [`feature_matrix()`](https://stufield.github.io/wranglr/dev/reference/feature_matrix.md)
  now work for a single feature. A one-column subset of a data frame was
  dropped to a vector, so
  [`center_scale()`](https://stufield.github.io/wranglr/dev/reference/center_scale.md)
  gave “All elements of `.l` must be of equal length”, and a recipe or
  [`feature_matrix()`](https://stufield.github.io/wranglr/dev/reference/feature_matrix.md)
  had no feature name (the recipe table had no `feature` column).
- [`center_scale()`](https://stufield.github.io/wranglr/dev/reference/center_scale.md)
  with only one of `center` or `scale` now keeps the parameters it
  applied in the stored `par_tbl`, so
  [`undo_center_scale()`](https://stufield.github.io/wranglr/dev/reference/center_scale.md)
  reverses it. Both means and sds were reset to 0 and 1, so the undo did
  nothing. Only the step that is not applied is now set to 0 (means) or
  1 (sds). A `par_tbl` that lacks the column of the step that is not
  applied now works; it was an error.
- [`create_kfold()`](https://stufield.github.io/wranglr/dev/reference/create_kfold.md)
  now errors with a clear message if `k` is greater than the number of
  rows of `data` (it gave “Tibble columns must have compatible sizes”).
- [`get_recipe_params()`](https://stufield.github.io/wranglr/dev/reference/get_recipe_params.md)
  now gives the “Method not implemented” error when `param` is not a
  single `"scale"` or `"center"`, in place of “the condition has length
  \> 1”. `param` is still required; the unreachable default
  `param = "scale"` of the `recipe` and `rcp` methods is removed.
- [`impute_missing()`](https://stufield.github.io/wranglr/dev/reference/impute.md)
  now needs at least 2 observed values to fit, so a vector of `NA` no
  longer gives `NaN` values (the check of 10 values counted the `NA`,
  and still does). Data outside the support of the distribution (a
  negative value for `"gamma"`, a value outside \[0, 1\] for `"beta"`)
  now gives a clear error in place of “L-BFGS-B needs finite values of
  ‘fn’”.
- `impute_missing(distr = "norm")` now imputes around the correct mean
  for data with a negative mean. The normal fit was bounded to a
  positive mean, so it returned a mean of `1e-06` and imputed values
  around 0. The fit now uses the closed form of the maximum likelihood
  estimate (the sample mean and the divide by `n` standard deviation) in
  place of [`optim()`](https://rdrr.io/r/stats/optim.html).
- [`match_samples()`](https://stufield.github.io/wranglr/dev/reference/match_samples.md)
  now works when the data have a column named `x` or `y` (it failed with
  “subscript out of bounds”), and when `idcol` is not a valid R name,
  such as `"Sample Id"` (a syntax error before).
- [`rebalance()`](https://stufield.github.io/wranglr/dev/reference/rebalance.md)
  now says that `var` must have exactly 2 distinct values (a missing
  value counts as one) in place of “length(unique(spl_vec)) == 2L is not
  TRUE”.
- [`scale_features()`](https://stufield.github.io/wranglr/dev/reference/scale_features.md)
  no longer warns “Missing scalar value” for non-numeric columns, and no
  longer fails when `scale_vec` has a value named for a non-numeric
  column (it is ignored, with the “extra scaling values” warning). It
  also now errors if `scale_vec` has no names; the check said “named”
  but only tested for numeric.

### Maintenance

- Removed the `.onLoad()` hook. It registered the internal
  `.get_indices()` methods, which is not needed because they are defined
  in the package namespace, where S3 dispatch finds them. It also copied
  `simdata` into the namespace; `simdata` is lazy-loaded data and is
  still available as
  [`wranglr::simdata`](https://stufield.github.io/wranglr/dev/reference/simdata.md)
  and after [`library(wranglr)`](https://stufield.github.io/wranglr).
  The internal `register_s3_method()` helper is removed with them.
- The README and the main vignette no longer call `imputeNAs()` (renamed
  [`impute_median()`](https://stufield.github.io/wranglr/dev/reference/impute.md)
  in `0.0.3`, so they failed) or show the deprecated annotation
  functions.
- Removed the unused internal `add_seq()`, which was only a copy of the
  helpr function of the same name.
- Removed unreachable code after the
  [`stop()`](https://rdrr.io/r/base/stop.html) of the `matrix` method of
  [`center_scale()`](https://stufield.github.io/wranglr/dev/reference/center_scale.md);
  the method still gives the same error.

## wranglr 0.0.3

### Breaking changes

- [`create_sumry_tbl()`](https://stufield.github.io/wranglr/dev/reference/create_sumry_tbl.md)
  now returns `Q25` and `Q75` columns in place of the `IQR` column. The
  quartiles do not assume a symmetric distribution. To get the old
  value, use `Q75 - Q25`.

- [`create_sumry_tbl()`](https://stufield.github.io/wranglr/dev/reference/create_sumry_tbl.md)
  now returns the count of non-missing values in `n`, and the count of
  all values in the new `total_n` column. `n` and `NAs` now sum to
  `total_n`. If you used `n` as the total count, use `total_n`.

- `imputeNAs()` is now
  [`impute_median()`](https://stufield.github.io/wranglr/dev/reference/impute.md).
  Its behaviour does not change. Replace all calls to `imputeNAs()` with
  [`impute_median()`](https://stufield.github.io/wranglr/dev/reference/impute.md).

- `impute_predictors()` is now defunct and gives an error when you call
  it, it will be fully deprecated/removed in future versions.

### New features

- New
  [`impute_missing()`](https://stufield.github.io/wranglr/dev/reference/impute.md)
  replaces `NA` values in a numeric vector with random draws from a
  fitted distribution. It estimates the distribution parameters with
  maximum likelihood. `distr` selects a Gaussian (`"norm"`, the
  default), Gamma (`"gamma"`), or Beta (`"beta"`) distribution, and
  `seed` makes the draws reproducible.

  ``` r

  x <- rnorm(10, mean = 10, sd = 5)
  x[c(2, 7)] <- NA_real_
  impute_missing(x)                   # Gaussian
  impute_missing(abs(x), "gamma")     # Gamma
  ```

### Minor improvements and fixes

- [`create_sumry_tbl()`](https://stufield.github.io/wranglr/dev/reference/create_sumry_tbl.md)
  now returns `Q25` and `Q75` columns in place of `IQR`, and a new
  `total_n` column. `n` now counts only non-missing values.

- [`create_sumry_tbl()`](https://stufield.github.io/wranglr/dev/reference/create_sumry_tbl.md)
  now keeps the class and level order of the first grouping column if it
  is a factor. The “Total” row is the last level. Other column types
  become `character`, so numeric grouping columns, such as `cyl` in
  `mtcars`, now work without conversion to a factor.

- [`create_sumry_tbl()`](https://stufield.github.io/wranglr/dev/reference/create_sumry_tbl.md)
  now returns `NA` for all statistics (except `total_n`, `NAs`, and `n`)
  when all values of `var` are missing, instead of an error.

## wranglr 0.0.2

#### New

- Updated and improved `create_summ_tbl()`
  - new name!
    - now is
      [`create_sumry_tbl()`](https://stufield.github.io/wranglr/dev/reference/create_sumry_tbl.md)
  - now uses
    [`dplyr::group_by()`](https://dplyr.tidyverse.org/reference/group_by.html)
    under the hood for ease of use
  - new snapshot tests
- New methods for `imputeNAs()`
  - character and factor S3 methods
  - imputes randomly by sampling according to the distribution of unique
    values in `x` and replaces
  - now the `.create_strata()` function can use `imputeNAs()`
  - does so internally using internal methods rather than on-the-fly
- S3 methods for `.get_indices()`
  - now dispatches correctly using S3 methods rather than
    [`switch()`](https://rdrr.io/r/base/switch.html) and complex logic

#### Bugs

- Fixed major bug in `imputeNAs()`
  - data frame method was indexing incorrectly
  - removed [`seq()`](https://rdrr.io/r/base/seq.html) call and index
    only on `p`
  - this was a bad one …

#### Improvements

- Create `vfold_splits()` unit tests and minor syntax clean up
  - added new unit tests (snapshots) for `vfold_splits()`
  - fixed a bug that was caused by using the names of breaks *after* An
    unlist
    - now uses a tmp `strat_vars` variable
  - all snapshots included under the `vfold_splits` variant
- Simplified `.get_indices.default()`
  - no just returns if unknown class
  - no more `NULL` for no stratification
  - this is now handled upstream, in `.vfold_splits()`
- Removed the `idx` param from `.get_indices()` methods
  - this was superfluous and a little hacky
  - solution isn’t great but considering it is just in the single data
    frame use case, maybe acceptable
- Cleaned up
  [`create_kfold()`](https://stufield.github.io/wranglr/dev/reference/create_kfold.md)
  - updated unit tests and simplified code
  - streamline methods, especially character and factor for
    `.get_indices()`
  - breaks now cannot be NA

#### Removed

- no longer imports the purrr package:
  - no longer uses
    [`purrr::transpose()`](https://purrr.tidyverse.org/reference/transpose.html)
  - uses base R and [`Map()`](https://rdrr.io/r/base/funprog.html)
    instead to invert lists
  - now uses
    [`helpr::piter()`](https://stufield.github.io/helpr/reference/liter.html)
    over
    [`purrr::pmap()`](https://purrr.tidyverse.org/reference/pmap.html)
- removed all mention of term “adat” and nuke S4 methods
  - the `'soma_adat'` class is also a data frame so this shouldn’t
    affect it too much to remove the method explicitly. Should cascade
    into the date frame method
  - checks in place to ensure attributes are not stripped

## wranglr 0.0.1 🎉

- Initial release! 🥳
  - this is `v0.0.1` tagged and released
