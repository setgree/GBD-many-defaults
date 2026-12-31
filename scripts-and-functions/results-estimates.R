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

# robustness: covariate-adjusted, and attention-check passers only (as for uptake above)
dissatisfaction_effects_adjusted <- df |>
  sum_lm_robust(dissat_chosen, condition + age + gender + education_num, dgts = 10) |>
  filter(grepl("^condition", term))
dissatisfaction_effects_attentive <- df_attentive |>
  sum_lm_robust(dissat_chosen, condition, dgts = 10) |>
  filter(grepl("^condition", term))
dissatisfaction_robustness_max_shift <- max(abs(c(
  dissatisfaction_effects_adjusted$estimate - dissatisfaction_effects_estimates$estimate[-1],
  dissatisfaction_effects_attentive$estimate - dissatisfaction_effects_estimates$estimate[-1])))

# Secondary outcomes ----------------------------------------------------------------

setup_dissatisfaction  <- lapply(setNames(arms, arms), \(arm) arm_rate("dissat_presentation", arm))
choices_dissatisfaction <- lapply(setNames(arms, arms), \(arm) arm_rate("dissat_choices", arm))
recalled_meal          <- lapply(setNames(arms, arms), \(arm) arm_rate("manip_ok", arm))

# Treatment 2 tofu choosers who said they had ordered chicken, and each arm's uptake
# counting only participants who knew they had ordered tofu (chose tofu and recalled it)
t2_tofu_choosers <- filter(df, condition == "T2", chose_veg == 1)
n_t2_tofu_choosers <- nrow(t2_tofu_choosers)
n_t2_tofu_misrecalled <- sum(t2_tofu_choosers$manip_ok == 0, na.rm = TRUE)
# share of each arm's tofu choosers who said they had ordered chicken
tofu_misrecalled_share <- df |>
  filter(chose_veg == 1) |>
  group_by(condition) |>
  summarise(rate = mean(manip_ok %in% 0), .groups = "drop") |>
  with(setNames(rate, condition))
knowing_uptake <- df |>
  group_by(condition) |>
  summarise(rate = mean(chose_veg == 1 & manip_ok %in% 1), .groups = "drop") |>
  with(setNames(rate, condition))
knowing_uptake_t4_vs_t2 <- df |>
  mutate(knowing_tofu = as.integer(chose_veg == 1 & manip_ok %in% 1)) |>
  (\(d) arm_contrast("knowing_tofu", "T2", "T4", data = d))()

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

# perceived plant-based uptake: the slider asks what percent will select the meal the
# participant selected, so a chicken chooser's answer implies 100 minus it for tofu.
# The gap is perceived minus actual tofu share in the same arm.
perceptions <- df |>
  mutate(perceived_tofu = ifelse(meal_chosen == "Tofu", norms_estimate, 100 - norms_estimate) / 100,
         perception_gap = perceived_tofu - chose_veg)
perceived_tofu_estimates <- lm_robust(perceived_tofu ~ 0 + condition, data = perceptions,
                                      se_type = "HC2", alpha = 0.05) |> tidy()  # each arm's mean, 95% CI
perception_gap_estimates <- lm_robust(perception_gap ~ 0 + condition, data = perceptions,
                                      se_type = "HC2", alpha = alpha) |> tidy()
perceived_tofu_effects_estimates <- perceptions |> sum_lm_robust(perceived_tofu, condition, dgts = 10)
perceived_tofu_effect <- lapply(setNames(treatment_arms, treatment_arms),
                                \(arm) effect_of(perceived_tofu_effects_estimates, paste0("condition", arm)))

# pooled across arms: mean perceived tofu share (95% CI, like each arm's share in Table 3) and the actual share
perceived_tofu_overall <- lm_robust(perceived_tofu ~ 1, data = perceptions, se_type = "HC2", alpha = 0.05) |> tidy()
uptake_overall <- mean(df$chose_veg)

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

# heterogeneous effects on uptake: each arm's effect within two subgroups, and the
# difference between them (the arm x subgroup interaction). Age is split at the median,
# gender compares women and men, education compares those with and without a four-year degree.
median_age <- median(df$age)
subgroups <- df |>
  mutate(older = as.integer(age >= median_age),
         male = case_when(gender == "Male" ~ 1L, gender == "Female" ~ 0L),
         four_year_degree = as.integer(education_num >= 5))
moderators <- c("older", "male", "four_year_degree")

# Gender compares women and men only. The pre-analysis plan's model (condition * gender) also
# includes the 62 participants in smaller categories. Those estimates rest on a handful of
# people per arm, so the paper doesn't report them:
#   - Prefer to self-identify (n = 5): two in T1 and one in T3, all of whom chose chicken, and
#     two in T4, both of whom chose tofu; none in Control or T2. The T1 interaction comes out at
#     -82 pp with p < .001, but only because both T1 participants made the same choice, which
#     leaves almost no variance to estimate. With five participants we don't read anything into it.
#   - Non-binary (n = 46, 4 to 14 per arm): none of the 12 in Control and T1 chose tofu, versus
#     8 of 14 in T2, so the T2 interaction is +33 pp (p = .02). Suggestive, but from about nine
#     people per arm.
#   - Prefer not to say (n = 11): too few to estimate.
# To reproduce:
# lm_robust(chose_veg ~ condition * gender, data = df, se_type = "HC2", alpha = alpha) |> tidy()

subgroup_effects <- lapply(moderators, \(moderator) lapply(0:1, \(level) {
  subgroup <- filter(subgroups, .data[[moderator]] == level)
  subgroup |>
    sum_lm_robust(chose_veg, condition, dgts = 10) |>
    filter(term != "(Intercept)") |>
    mutate(arm = sub("condition", "", term), moderator = moderator, level = level, n = nrow(subgroup))
}) |> bind_rows()) |> bind_rows()

subgroup_differences <- lapply(moderators, \(moderator) {
  lm_robust(as.formula(paste("chose_veg ~ condition *", moderator)),
            data = filter(subgroups, !is.na(.data[[moderator]])), se_type = "HC2", alpha = alpha) |>
    tidy() |>
    filter(grepl(":", term)) |>
    transmute(arm = sub("condition(T[1-4]):.*", "\\1", term), moderator = moderator,
              estimate, ci_low = conf.low, ci_high = conf.high, p_value = p.value)
}) |> bind_rows()

difference_by <- function(moderator_name) {
  with(filter(subgroup_differences, moderator == moderator_name), setNames(estimate, arm))
}
age_differences       <- difference_by("older")             # older minus younger
gender_differences    <- difference_by("male")              # men minus women
education_differences <- difference_by("four_year_degree")  # degree minus no degree

t2_effect_younger <- with(filter(subgroup_effects, moderator == "older", level == 0, arm == "T2"), estimate)
t2_effect_older   <- with(filter(subgroup_effects, moderator == "older", level == 1, arm == "T2"), estimate)
n_gender_other       <- sum(is.na(subgroups$male))              # non-binary, self-described, or declined
n_education_declined <- sum(is.na(subgroups$four_year_degree))

# dietary identity from the free-text item; vegetarians, vegans, and pescatarians avoid meat
diet_categories <- df |> mutate(diet_category = classify_diet(diet_text))
meat_avoiders <- filter(diet_categories, diet_category %in% c("Vegetarian", "Vegan", "Pescatarian"))
n_meat_avoiders <- nrow(meat_avoiders)
n_meat_avoiders_chose_tofu <- sum(meat_avoiders$chose_veg)

# Discussion ------------------------------------------------------------------------

# Treatment 4 vs. Treatment 3 beyond the primary outcomes: dissatisfaction with how the
# choices were presented, and perceived tofu share
environmental_vs_inclusivity_setup     <- arm_contrast("dissat_presentation", "T3", "T4")
environmental_vs_inclusivity_perceived <- arm_contrast("perceived_tofu", "T3", "T4", data = perceptions)

# participants guess that their own meal is popular, so an arm with more tofu choosers
# has a higher mean perceived tofu share even without any change in beliefs.
# Perceived tofu share by meal chosen, Treatments 3 and 4 pooled. Within each meal, T4 - T3
# was +2.6 pp. (99% CI [-2.7, 8.0]) among tofu choosers and +1.0 pp. (99% CI [-1.3, 3.2])
# among chicken choosers; these are descriptive, since meal choice is itself affected by arm.
# To reproduce: arm_contrast("perceived_tofu", "T3", "T4",
#   data = filter(perceptions, meal_chosen == "Tofu"))  # or "Chicken"
perceived_tofu_by_meal_t3_t4 <- perceptions |>
  filter(condition %in% c("T3", "T4")) |>
  group_by(meal_chosen) |>
  summarise(rate = mean(perceived_tofu), .groups = "drop") |>
  with(setNames(rate, meal_chosen))

# Treatment 4 had more vegetarians, vegans, and pescatarians than Treatment 3; the
# T4 - T3 uptake gap with all of them dropped
meat_avoiders_by_arm <- table(meat_avoiders$condition)
meat_eaters <- filter(diet_categories, !diet_category %in% c("Vegetarian", "Vegan", "Pescatarian"))
environmental_vs_inclusivity_uptake_meat_eaters <- arm_contrast("chose_veg", "T3", "T4", data = meat_eaters)

# framed defaults (Treatments 3 and 4) vs. Treatments 1 and 2, pooled. The gaps in
# dissatisfaction and recall come from Treatment 2: t1_vs_framed_max_gap is the largest
# gap between Treatment 1 and the framed defaults' average on those three measures.
framed_vs_unframed_data <- df |>
  filter(condition %in% treatment_arms) |>
  mutate(framed = as.integer(condition %in% c("T3", "T4")))
framed_vs_unframed <- lapply(
  c(uptake = "chose_veg", dissatisfaction = "dissat_chosen", setup = "dissat_presentation", recall = "manip_ok"),
  \(outcome) framed_vs_unframed_data |>
    sum_lm_robust(!!rlang::sym(outcome), framed, dgts = 10) |>
    effect_of("framed"))
t1_vs_framed_max_gap <- max(sapply(list(dissatisfaction, setup_dissatisfaction, recalled_meal), \(rates)
  abs(rates$T1$rate - mean(c(rates$T3$rate, rates$T4$rate)))))

# Treatment 2's upper 99% bound on the dissatisfaction increase among attention-check passers.
# Not cited in the prose. It is 10.1 pp., just over the 10 pp. signal (9.9 pp. in the full sample); Table 6 reports it.
dissatisfaction_t2_ci_high_attentive <- effect_of(dissatisfaction_effects_attentive, "conditionT2")$ci_high
