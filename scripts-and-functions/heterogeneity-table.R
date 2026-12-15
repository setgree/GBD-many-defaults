#' Table 4: treatment effects on uptake by age, gender, and education. Each block gives
#' each arm's effect relative to control within two subgroups, then the difference
#' between those effects.
#' Expects subgroup_effects, subgroup_differences, and median_age (results-estimates.R)
#' and effect_cell (functions.R).
#' Output: `table_4`, a data frame ready for knitr::kable().

arms_wide <- function(rows) {
  rows |>
    transmute(arm, value = effect_cell(estimate, ci_low, ci_high)) |>
    tidyr::pivot_wider(names_from = arm, values_from = value)
}

subgroup_row <- function(moderator_name, level_value, label) {
  rows <- filter(subgroup_effects, moderator == moderator_name, level == level_value)
  arms_wide(rows) |> mutate(Subgroup = label, n = as.character(rows$n[1]), .before = 1)
}

difference_row <- function(moderator_name, label) {
  arms_wide(filter(subgroup_differences, moderator == moderator_name)) |>
    mutate(Subgroup = label, .before = 1)
}

moderator_block <- function(heading, moderator_name, labels, difference_label) {
  bind_rows(tibble(Subgroup = heading),
            subgroup_row(moderator_name, 0, labels[1]),
            subgroup_row(moderator_name, 1, labels[2]),
            difference_row(moderator_name, difference_label))
}

table_4 <- bind_rows(
  moderator_block("Age", "older",
                  c(paste("Younger than", median_age), paste(median_age, "or older")),
                  "Difference (older minus younger)"),
  moderator_block("Gender", "male", c("Women", "Men"), "Difference (men minus women)"),
  moderator_block("Education", "four_year_degree",
                  c("Less than a four-year degree", "Four-year degree or higher"),
                  "Difference (degree minus no degree)")) |>
  mutate(across(everything(), \(x) coalesce(x, ""))) |>
  rename(`Treatment 1` = T1, `Treatment 2` = T2, `Treatment 3` = T3, `Treatment 4` = T4)
