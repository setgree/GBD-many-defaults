#' Table 2: the two primary outcomes by arm. Rates and effects are shown to two
#' decimals so that each displayed rate minus control's equals the displayed effect.
#' Expects df (load-survey-data.R), and arm_proportions, sum_lm_robust, rate_cell, and
#' effect_cell (functions.R).
#' Output: `table_2`, a data frame ready for knitr::kable().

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
  rename(Arm = condition) |>
  mutate(Arm = sub("^T(\\d)$", "Treatment \\1", Arm))  # "T1" -> "Treatment 1", as in the other tables
