#' Table 3: actual and perceived plant-based uptake by arm, at two decimals like Table 2.
#' Expects df (load-survey-data.R), the perception estimates from results-estimates.R,
#' and arm_proportions, rate_cell, and effect_cell (functions.R).
#' Output: `table_3`, a data frame ready for knitr::kable().

arm_of <- function(term) sub("condition", "", term)

actual_uptake <- df |> arm_proportions(chose_veg) |>
  transmute(condition = as.character(condition), `Chose tofu` = rate_cell(proportion, ci_low, ci_high))
perceived_uptake <- perceived_tofu_estimates |>
  transmute(condition = arm_of(term), `Perceived tofu share` = rate_cell(estimate, conf.low, conf.high))
perception_effects <- perceived_tofu_effects_estimates |>
  filter(term != "(Intercept)") |>
  transmute(condition = arm_of(term), `Effect on perception (pp.)` = effect_cell(estimate, ci_low, ci_high))
perception_gaps <- perception_gap_estimates |>
  transmute(condition = arm_of(term), `Perceived minus actual (pp.)` = effect_cell(estimate, conf.low, conf.high))

table_3 <- actual_uptake |>
  left_join(perceived_uptake, by = "condition") |>
  left_join(perception_effects, by = "condition") |>
  left_join(perception_gaps, by = "condition") |>
  mutate(`Effect on perception (pp.)` = ifelse(is.na(`Effect on perception (pp.)`), "(reference)",
                                               `Effect on perception (pp.)`)) |>
  rename(Arm = condition) |>
  mutate(Arm = sub("^T(\\d)$", "Treatment \\1", Arm))  # "T1" -> "Treatment 1", as in the other tables
