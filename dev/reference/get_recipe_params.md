# Get Parameters From A Recipe

Get mean and standard deviations used to center/scale data from a
prepped recipe.

## Usage

``` r
get_recipe_params(recipe, param)
```

## Arguments

- recipe:

  Prepped `recipe` or `rcp` class object.

- param:

  `character(1)`. Possible values are `center` or `scale`.

## Value

A named numeric vector with means (`step = 'center'`) or standard
deviations (`step = scale'`). Names correspond to recipe predictors.

## Examples

``` r
mt4 <- mtcars[, c("mpg", "disp", "hp", "wt")]

# a prepped `recipe` from the recipes package
rec <- recipes::recipe(~ ., data = mt4) |>
  recipes::step_log(recipes::all_predictors(), base = 10) |>
  recipes::step_center(recipes::all_predictors()) |>
  recipes::step_scale(recipes::all_predictors()) |>
  recipes::prep(training = mt4)
get_recipe_params(rec, "scale")
#>       mpg      disp        hp        wt 
#> 0.1293213 0.2554850 0.2063913 0.1378878 
get_recipe_params(rec, "center")
#>       mpg      disp        hp        wt 
#> 1.2844322 2.2951750 2.1201911 0.4871651 

# a `rcp` recipe, made by `create_recipe()`; the same values
rcp <- create_recipe(mt4)
get_recipe_params(rcp, "scale")
#>       mpg      disp        hp        wt 
#> 0.1293213 0.2554850 0.2063913 0.1378878 
get_recipe_params(rcp, "center")
#>       mpg      disp        hp        wt 
#> 1.2844322 2.2951750 2.1201911 0.4871651 
```
