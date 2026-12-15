#' Table 5: robustness of both primary hypotheses. Each row is one specification, each
#' cell an arm's effect relative to control with its 99% confidence interval.
#' Expects df and df_attentive (load-survey-data.R) and effect_cell (functions.R).
#' Output: `table_5`, a data frame ready for knitr::kable().

treatment_effects <- function(data, outcome, covariates = NULL) {
  rhs <- paste(c("condition", covariates), collapse = " + ")
  lm_robust(as.formula(paste(outcome, "~", rhs)), data = data, se_type = "HC2", alpha = alpha) |>
    tidy() |>
    filter(grepl("^condition", term)) |>
    transmute(arm = sub("condition", "", term), value = effect_cell(estimate, conf.low, conf.high))
}

specifications <- list(
  "As registered"            = list(data = df,           covariates = NULL),
  "Adjusted for covariates"  = list(data = df,           covariates = c("age", "gender", "education_num")),
  "Attention-check passers"  = list(data = df_attentive, covariates = NULL))

robustness_rows <- function(outcome) {
  lapply(names(specifications), \(name) {
    spec <- specifications[[name]]
    treatment_effects(spec$data, outcome, spec$covariates) |>
      tidyr::pivot_wider(names_from = arm, values_from = value) |>
      mutate(Specification = name, .before = 1)
  }) |> bind_rows()
}

table_5 <- bind_rows(
  tibble(Specification = "H1: Plant-based uptake"),
  robustness_rows("chose_veg"),
  tibble(Specification = "H2: Dissatisfaction with the chosen meal"),
  robustness_rows("dissat_chosen")) |>
  mutate(across(everything(), \(x) coalesce(x, ""))) |>
  rename(`Treatment 1` = T1, `Treatment 2` = T2, `Treatment 3` = T3, `Treatment 4` = T4)
