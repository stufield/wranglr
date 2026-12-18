# The `wranglr` package

## Overview

The `wranglr` package contains general functions necessary to manipulate
and wrangle internal `R` representations of proteomic data into
convenient forms for analysis.

------------------------------------------------------------------------

## Installation

``` r

# current dev version
remotes::install_github("stufield/wranglr")

# or a specific version
remotes::install_github("stufield/wranglr@v0.0.2")
```

------------------------------------------------------------------------

## Usage

To load `wranglr` simply make a call to
[`library()`](https://rdrr.io/r/base/library.html) as usual:

``` r

library(wranglr)
```

## Help summary of the package

``` r

library(help = wranglr)
```

------------------------------------------------------------------------

## Useful functions in `wranglr`

### Transforming Data

- [`center_scale()`](https://stufield.github.io/wranglr/dev/reference/center_scale.md)
- [`create_recipe()`](https://stufield.github.io/wranglr/dev/reference/create_recipe.md)

``` r

scaled <- center_scale(mtcars)
apply(feature_matrix(scaled), 2, mean) |> sum()  # mean = 0
#> [1] -1.64365e-15
apply(feature_matrix(scaled), 2, sd)             # sd = 1
#>  mpg  cyl disp   hp drat   wt qsec   vs   am gear carb 
#>    1    1    1    1    1    1    1    1    1    1    1

# `create_recipe()`
rcp <- create_recipe(mtcars)
rcp
#> ══ Pre-processing recipe ═══════════════════════════════════════════════════════════════════════════
#> 
#> ─── Training data:
#> ✓ Data containing 32 samples used in recipe
#> ✓ RFU features ( n = 11 ) will be processed by:
#> 
#> ─── Steps:
#> • log10-transformed      ✓
#> • Centered (mean = 0)    ✓
#> • Scaled (sd = 1)        ✓
#> ════════════════════════════════════════════════════════════════════════════════════════════════════
```

------------------------------------------------------------------------

### Imputing Data

- [`impute_outliers()`](https://stufield.github.io/wranglr/dev/reference/impute_outliers.md)
  (uses
  [`helpr::get_outliers()`](https://stufield.github.io/helpr/reference/get_outliers.html))
- [`impute_median()`](https://stufield.github.io/wranglr/dev/reference/impute.md)
- [`impute_missing()`](https://stufield.github.io/wranglr/dev/reference/impute.md)

``` r

# Outliers
x <- withr::with_seed(1, rnorm(10))   # normal
x <- c(x, 100)                        # add outlier
get_outliers(x)                       # index of the outlier
#> [1] 11

# parameters stored in attributes (parametric only)
attributes(get_outliers(x, type = "para"))
#> $mu
#> [1] 0.1157106
#> 
#> $sigma
#> [1] 0.9440787
#> 
#> $crit
#> [1] -2.716526  2.947947

# Impute 11th value
impute_outliers(x)
#>  [1] -0.6264538  0.1836433 -0.8356286  1.5952808  0.3295078 -0.8204684  0.4874291  0.7383247
#>  [9]  0.5757814 -0.3053884  2.9479467

# Impute NAs
x <- withr::with_seed(1, rnorm(6))
x[ c(3, 5) ] <- NA
median(x, na.rm = TRUE)
#> [1] -0.2214052

impute_median(x)
#> [1] -0.6264538  0.1836433 -0.2214052  1.5952808 -0.2214052 -0.8204684

table(impute_median(x))
#> 
#> -0.820468384118015 -0.626453810742332 -0.221405243260125  0.183643324222082   1.59528080213779 
#>                  1                  1                  2                  1                  1
```

------------------------------------------------------------------------

### Binding Data

- [`bind_intersect()`](https://stufield.github.io/wranglr/dev/reference/bind.md)
- [`bind_union()`](https://stufield.github.io/wranglr/dev/reference/bind.md)

``` r

df1 <- data.frame(a = 1, b = 2, c = 3, row.names = "A")
df2 <- data.frame(a = 4, b = 5, d = 6, row.names = "B")
df3 <- data.frame(a = 7, b = 8, e = 9, row.names = "C")
list_df  <- list(a = df1, b = df2, c = df3)
list_df
#> $a
#>   a b c
#> A 1 2 3
#> 
#> $b
#>   a b d
#> B 4 5 6
#> 
#> $c
#>   a b e
#> C 7 8 9

bind_intersect(list_df)
#>   data a b
#> A    a 1 2
#> B    b 4 5
#> C    c 7 8

bind_union(list_df)
#>   data a b  c  d  e
#> A    a 1 2  3 NA NA
#> B    b 4 5 NA  6 NA
#> C    c 7 8 NA NA  9
```

------------------------------------------------------------------------

### Selecting Feature Data

- [`refactor_data()`](https://stufield.github.io/wranglr/dev/reference/refactor_data.md)
- [`feature_matrix()`](https://stufield.github.io/wranglr/dev/reference/feature_matrix.md)

``` r

df  <- data.frame(a = factor(c("a", "b")), b = 1:2L)
foo <- df[df$a == "a", ]
foo
#>   a b
#> 1 a 1

levels(foo$a)   # 2 levels! "b" is a ghost level
#> [1] "a" "b"

bar <- refactor_data(foo)
levels(bar$a)   # 1 level now
#> [1] "a"
```

------------------------------------------------------------------------

### Sequence IDs and Annotations (deprecated)

The annotation functions
[`get_anno()`](https://stufield.github.io/wranglr/dev/reference/anno.md),
[`grep_anno()`](https://stufield.github.io/wranglr/dev/reference/anno.md),
[`seq_lookup()`](https://stufield.github.io/wranglr/dev/reference/anno.md),
and
[`seqify()`](https://stufield.github.io/wranglr/dev/reference/anno.md)
are deprecated as of wranglr `0.0.4` and will be removed in a future
version. They still work, but each call gives a deprecation warning.
