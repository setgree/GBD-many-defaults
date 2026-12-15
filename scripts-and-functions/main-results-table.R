#' Table 2: the two primary outcomes by arm. Rates and effects are shown to two
#' decimals so that each displayed rate minus control's equals the displayed effect.
#' Expects df (load-survey-data.R), arm_proportions and sum_lm_robust (functions.R).
#' Output: `table_2`, a data frame ready for knitr::kable().

rate_cell <- function(p, lo, hi) sprintf("%.2f%% [%.2f, %.2f]", 100 * p, 100 * lo, 100 * hi)
effect_cell <- function(est, lo, hi) sprintf("%.2f [%.2f, %.2f]", 100 * est, 100 * lo, 100 * hi)

outcome_columns <- function(outcome, rate_name, effect_name) {
  rates <- df |> arm_proportions(!!rlang::sym(outcome)) |>
    transmute(condition = as.character(condition), n, rate = rate_cell(proportion, ci_low, ci_high))
  effects <- df |> sum_lm_robust(!!rlang::sym(outcome), condition, dgts = 10) |>
    filter(term != "(Intercept)") |>
    transmute(condition = sub("condition", "", term), effect = effect_cell(estimate, ci_low, ci_high))
  left_join(rates, effects, by = "condition") |>
    mutate(effect = ifelse(is.na(effect), "(reference)", effect)) |>
    rename(!!rate_name := rate, !!effect_name := effect)
}

table_2 <- outcome_columns("chose_veg", "Chose tofu", "Uptake effect (pp.)") |>
  left_join(select(outcome_columns("dissat_chosen", "Dissatisfied", "Dissatisfaction effect (pp.)"), -n),
            by = "condition") |>
  rename(Arm = condition)
