#' Every estimate the Results section cites, computed from the data.
#'
#' Expects df and df_attentive from load-survey-data.R and the helpers in
#' functions.R. Proportions and effects are on the 0-1 scale; the Rmd formats
#' them inline with the fmt_* helpers. Effects are from linear probability models
#' with HC2 standard errors and 99% confidence intervals (sum_lm_robust's default).

# one row of an lm_robust summary as a named list: estimate, ci_low, ci_high, p_value
effect_of <- function(estimates, term_name) {
  row <- estimates[estimates$term == term_name, ]
  list(estimate = row$estimate, ci_low = row$ci_low, ci_high = row$ci_high, p_value = row$p_value)
}

# a contrast between two arms, the second arm minus the first
arm_contrast <- function(outcome, reference_arm, comparison_arm, data = df) {
  data |>
    filter(condition %in% c(reference_arm, comparison_arm)) |>
    mutate(condition = factor(condition, levels = c(reference_arm, comparison_arm))) |>
    sum_lm_robust(!!rlang::sym(outcome), condition, dgts = 10) |>
    effect_of(paste0("condition", comparison_arm))
}

# rate of a 0/1 outcome in one arm, with its 95% Wilson interval
arm_rate <- function(outcome, arm, data = df) {
  rates <- data |> arm_proportions(!!rlang::sym(outcome))
  row <- rates[rates$condition == arm, ]
  list(rate = row$proportion, ci_low = row$ci_low, ci_high = row$ci_high)
}

treatment_arms <- c("T1", "T2", "T3", "T4")

# Plant-based uptake (first hypothesis) ---------------------------------------------

uptake <- lapply(setNames(arms, arms), \(arm) arm_rate("chose_veg", arm))

uptake_effects_estimates <- df |> sum_lm_robust(chose_veg, condition, dgts = 10)
uptake_effect <- lapply(setNames(treatment_arms, treatment_arms),
                        \(arm) effect_of(uptake_effects_estimates, paste0("condition", arm)))

# robustness: covariate-adjusted, and attention-check passers only
uptake_effects_adjusted <- df |>
  sum_lm_robust(chose_veg, condition + age + gender + education_num, dgts = 10) |>
  filter(grepl("^condition", term))
uptake_effects_attentive <- df_attentive |>
  sum_lm_robust(chose_veg, condition, dgts = 10) |>
  filter(grepl("^condition", term))
uptake_robustness_max_shift <- max(abs(c(
  uptake_effects_adjusted$estimate - uptake_effects_estimates$estimate[-1],
  uptake_effects_attentive$estimate - uptake_effects_estimates$estimate[-1])))

# Dissatisfaction with the chosen meal (second hypothesis) --------------------------

dissatisfaction <- lapply(setNames(arms, arms), \(arm) arm_rate("dissat_chosen", arm))

dissatisfaction_effects_estimates <- df |> sum_lm_robust(dissat_chosen, condition, dgts = 10)
dissatisfaction_effect <- lapply(setNames(treatment_arms, treatment_arms),
                                 \(arm) effect_of(dissatisfaction_effects_estimates, paste0("condition", arm)))

dissatisfaction_attentive_max <- max((df_attentive |> arm_proportions(dissat_chosen))$ci_high)

# Secondary outcomes ----------------------------------------------------------------

setup_dissatisfaction  <- lapply(setNames(arms, arms), \(arm) arm_rate("dissat_presentation", arm))
choices_dissatisfaction <- lapply(setNames(arms, arms), \(arm) arm_rate("dissat_choices", arm))
recalled_meal          <- lapply(setNames(arms, arms), \(arm) arm_rate("manip_ok", arm))

setup_effects_estimates <- df |> sum_lm_robust(dissat_presentation, condition, dgts = 10)
setup_effect <- lapply(setNames(treatment_arms, treatment_arms),
                       \(arm) effect_of(setup_effects_estimates, paste0("condition", arm)))

choices_dissatisfaction_range <- range(sapply(choices_dissatisfaction, `[[`, "rate"))
recalled_meal_other_arms_range <- range(sapply(recalled_meal[c("Control", "T1", "T3", "T4")], `[[`, "rate"))

# descriptive norms: mean estimate of how many others chose the same meal, by meal chosen
norms_by_meal <- df |>
  group_by(condition, meal_chosen) |>
  summarise(mean_estimate = mean(norms_estimate, na.rm = TRUE), .groups = "drop")
norms_tofu <- with(filter(norms_by_meal, meal_chosen == "Tofu"), setNames(mean_estimate, condition))
norms_chicken_range <- range(filter(norms_by_meal, meal_chosen == "Chicken")$mean_estimate)
norms_tofu_t2_to_t4_range <- range(norms_tofu[c("T2", "T3", "T4")])

# Exploratory contrasts -------------------------------------------------------------

framed_vs_bare_data <- df |>
  filter(condition %in% c("T1", "T3", "T4")) |>
  mutate(framed = as.integer(condition %in% c("T3", "T4")))
framed_vs_bare_uptake <- framed_vs_bare_data |>
  sum_lm_robust(chose_veg, framed, dgts = 10) |> effect_of("framed")
framed_vs_bare_dissatisfaction <- framed_vs_bare_data |>
  sum_lm_robust(dissat_chosen, framed, dgts = 10) |> effect_of("framed")

environmental_vs_inclusivity_uptake          <- arm_contrast("chose_veg", "T3", "T4")
environmental_vs_inclusivity_dissatisfaction <- arm_contrast("dissat_chosen", "T3", "T4")
checkbox_vs_environmental_uptake             <- arm_contrast("chose_veg", "T4", "T2")
checkbox_vs_inclusivity_uptake               <- arm_contrast("chose_veg", "T3", "T2")
checkbox_vs_preselected_uptake               <- arm_contrast("chose_veg", "T1", "T2")
checkbox_vs_preselected_dissatisfaction      <- arm_contrast("dissat_chosen", "T1", "T2")

# heterogeneous effects by age (above vs. below the median)
median_age <- median(df$age)
age_interaction_estimates <- lm_robust(chose_veg ~ condition * I(age >= median_age), data = df,
                                       se_type = "HC2", alpha = alpha) |> tidy()
age_interaction_t2 <- age_interaction_estimates[age_interaction_estimates$term == "conditionT2:I(age >= median_age)TRUE", ]
t2_effect_younger <- age_interaction_estimates$estimate[age_interaction_estimates$term == "conditionT2"]
t2_effect_older   <- t2_effect_younger + age_interaction_t2$estimate

# dietary identity from the free-text item; vegetarians, vegans, and pescatarians avoid meat
diet_categories <- df |> mutate(diet_category = classify_diet(diet_text))
meat_avoiders <- filter(diet_categories, diet_category %in% c("Vegetarian", "Vegan", "Pescatarian"))
n_meat_avoiders <- nrow(meat_avoiders)
n_meat_avoiders_chose_tofu <- sum(meat_avoiders$chose_veg)
