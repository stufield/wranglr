#' Get Parameters From A Recipe
#'
#' Get mean and standard deviations used to
#'   center/scale data from a prepped recipe.
#'
#' @param recipe Prepped `recipe` or `rcp` class object.
#' @param param `character(1)`. Possible values are `center` or `scale`.
#'
#' @return A named numeric vector with means (`step = 'center'`)
#'   or standard deviations (`step = scale'`). Names correspond
#'   to recipe predictors.
#'
#' @examples
#' mt4 <- mtcars[, c("mpg", "disp", "hp", "wt")]
#'
#' # a prepped `recipe` from the recipes package
#' rec <- recipes::recipe(~ ., data = mt4) |>
#'   recipes::step_log(recipes::all_predictors(), base = 10) |>
#'   recipes::step_center(recipes::all_predictors()) |>
#'   recipes::step_scale(recipes::all_predictors()) |>
#'   recipes::prep(training = mt4)
#' get_recipe_params(rec, "scale")
#' get_recipe_params(rec, "center")
#'
#' # a `rcp` recipe, made by `create_recipe()`; the same values
#' rcp <- create_recipe(mt4)
#' get_recipe_params(rcp, "scale")
#' get_recipe_params(rcp, "center")
#' @export
get_recipe_params <- function(recipe, param) {
  # `param` is required (no default): it is checked here, before dispatch, so
  # a default on the methods could never be used. A `param` that is not a
  # single string used to fail in `if ()` with "the condition has length > 1"
  if ( !is.character(param) || length(param) != 1L ||
       !param %in% c("scale", "center") ) {
    stop("Method not implemented for param '", param,
         "'. Possible values are 'scale' and 'center'.", call. = FALSE)
  }
  UseMethod("get_recipe_params")
}

#' @noRd
#' @export
get_recipe_params.default <- function(recipe, param) {
  stop(
    "Couldn't find a S3 method for this class object: ", value(class(recipe)),
    call. = FALSE
  )
}

#' @noRd
#' @importFrom stats setNames
#' @export
get_recipe_params.recipe <- function(recipe, param) {
  stepnames <- vapply(recipe$steps, function(step) class(step)[1L], "")
  steps <- setNames(recipe$steps, stepnames)

  rec_step <- steps[[paste0("step_", param)]]
  if ( is.null(rec_step) ) {
    warning("`recipe` has no ", value(param), " step. Returning NULL.",
            call. = FALSE)
    return(NULL)
  }

  param_name <- ifelse(param == "scale", "sds", "means")
  rec_step[[param_name]]
}
