#' Core Results from estimatr::lm_robust() in a Neat Table
#'
#' The lm_robust() counterpart to sum_lm() in MAP-reduction-meta. Fits an OLS model
#' with HC2 standard errors (the registered estimator) and returns one row per term,
#' with a confidence interval at 1 - alpha. Works with piping, e.g.
#' `df |> sum_lm_robust(chose_veg, condition)` or
#' `df |> filter(condition %in% c("T1", "T3")) |> sum_lm_robust(dissat_chosen, condition)`.
#'
#' @param dataset The analysis data frame.
#' @param y The outcome, unquoted (e.g. chose_veg).
#' @param x The right-hand side, unquoted; may be several terms (e.g. condition + age).
#' @param alpha Sets the CI level, 1 - alpha. Defaults to the registered 0.01, i.e. 99% CIs.
#' @param dgts Digits for rounding (default: 4).
#' @return A data frame: term, estimate, std_error, ci_low, ci_high, p_value.
#'

sum_lm_robust <- function(dataset, y, x, alpha = 0.01, dgts = 4) {
  y <- dplyr::enexpr(y)
  x <- dplyr::enexpr(x)

  model <- estimatr::lm_robust(formula = as.formula(paste(deparse(y), "~", deparse(x))),
                               data = dataset, se_type = "HC2", alpha = alpha)

  broom::tidy(model) |>
    dplyr::transmute(term,
                     estimate  = round(estimate, dgts),
                     std_error = round(std.error, dgts),
                     ci_low    = round(conf.low, dgts),
                     ci_high   = round(conf.high, dgts),
                     p_value   = p.value)
}
