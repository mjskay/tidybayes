# get_variables
#
# Author: mjskay
###############################################################################


#' Get the names of the variables in a fitted Bayesian model
#'
#' Get a character vector of the names of the variables in a variety of fitted
#' Bayesian model types. All models supported by [tidy_draws()] are
#' supported.
#'
#' This function is often useful for inspecting a model interactively in order
#' to construct calls to [spread_draws()] or [gather_draws()]
#' in order to extract draws from models in a tidy format.
#'
#' @template param-model
#' @return A character vector of variable names in the fitted model.
#' @author Matthew Kay
#' @seealso [spread_draws()], [gather_draws()].
#' @keywords manip
#' @examples
#'
#' data(line, package = "coda")
#' get_variables(line)
#'
#' data(RankCorr, package = "ggdist")
#' get_variables(RankCorr)
#'
#' @importFrom magrittr %>%
#' @export
get_variables = function(model) UseMethod("get_variables")

#' @rdname get_variables
#' @export
get_variables.default = function(model) {
  #default method just uses tidy_draws; could add faster model-type-specific methods
  model %>%
    tidy_draws() %>%
    names() %>%
    setdiff(c(".chain", ".iteration", ".draw"))
}


#' @rdname get_variables
#' @export
get_variables.mcmc = function(model) {
  coda::varnames(model, allow.null = FALSE)
}

#' @rdname get_variables
#' @export
get_variables.mcmc.list = get_variables.mcmc


#' @rdname get_variables
#' @export
get_variables.stanfit = function(model) {
  variables = as.list(dimnames(model))$parameters
  if (length(variables) == 0L) {
    return(get_variables.default(model))
  }
  with_rstan_sampler_variables(variables, model)
}


#' @rdname get_variables
#' @export
get_variables.stanreg = function(model) {
  if (!identical(model$algorithm, "sampling")) {
    return(get_variables.default(model))
  }

  variables = as.list(dimnames(model$stanfit))$parameters
  # Match the exclusions in rstanarm's posterior array conversion.
  variables = grep("mean_PPD|log-posterior", variables, invert = TRUE, value = TRUE)
  if (inherits(model, "lmerMod")) {
    variables = grep("_NEW_", variables, fixed = TRUE, invert = TRUE, value = TRUE)
  }
  if (length(variables) <= 1L) {
    return(get_variables.default(model))
  }
  with_rstan_sampler_variables(variables, model$stanfit, model)
}


#' @rdname get_variables
#' @export
get_variables.brmsfit = function(model) {
  if (inherits(model$fit, "stanfit")) {
    return(get_variables(model$fit))
  }
  get_variables.default(model)
}


with_rstan_sampler_variables = function(variables, stanfit, model = stanfit) {
  # Sampler diagnostics repeat the same columns across chains.
  sampler_params = rstan_sampler_params(stanfit)
  sampler_variables = unique(unlist(lapply(sampler_params, colnames), use.names = FALSE))
  variables = c(variables, sampler_variables)
  draw_names = c(".chain", ".iteration", ".draw", variables)

  # Let the usual conversion handle name repairs and reserved draw columns.
  if (!identical(draw_names, vctrs::vec_as_names(draw_names, repair = "unique", quiet = TRUE))) {
    return(get_variables.default(model))
  }
  variables
}
