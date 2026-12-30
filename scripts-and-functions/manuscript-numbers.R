#' Every number the manuscript's prose cites, computed from the data.
#'
#' Expects df_raw, df, and df_attentive from load-survey-data.R. Objects hold raw
#' numbers (counts, or proportions on the 0-1 scale); the Rmd formats them inline
#' with the fmt_* helpers in functions.R. Grouped by the section that cites them.

# Participant flow (Population; matches Figure 1) ---------------------------------

not_randomized <- read_csv("./data/GBD_defaults_not_randomized.csv", show_col_types = FALSE)

n_left_before_randomization <- not_randomized$n[not_randomized$reason == "Left the survey before random assignment"]
n_declined_consent          <- not_randomized$n[not_randomized$reason == "Declined consent"]
n_not_randomized            <- sum(not_randomized$n)
n_randomized                <- nrow(df_raw)
n_began                     <- n_randomized + n_not_randomized

randomized_per_arm <- table(df_raw$condition)
stopifnot(length(unique(randomized_per_arm)) == 1)  # prose says "N to each arm"
n_randomized_per_arm <- unname(randomized_per_arm[1])

n_not_finished    <- sum(!df_raw$finished)
n_not_finished_t2 <- sum(!df_raw$finished & df_raw$condition == "T2")

# what non-finishers answered before leaving. A T2 tofu order means the page was
# submitted with the box checked; a blank T2 box is coded chicken, so T2 "chicken"
# non-finishers may simply have left on the choice page.
non_finishers <- filter(df_raw, !finished)
stopifnot(all(is.na(non_finishers$dissat_chosen)))  # prose says none rated their meal
n_not_finished_t2_tofu    <- sum(non_finishers$condition == "T2" & non_finishers$chose_veg %in% 1L)
n_not_finished_other      <- sum(non_finishers$condition != "T2")
n_not_finished_other_tofu <- sum(non_finishers$condition != "T2" & non_finishers$chose_veg %in% 1L)

n_analyzed            <- nrow(df)
analyzed_per_arm      <- table(df$condition)
n_analyzed_arm_min    <- min(analyzed_per_arm)
n_analyzed_arm_max    <- max(analyzed_per_arm)
n_attentive           <- nrow(df_attentive)
n_failed_attention    <- n_analyzed - n_attentive

# Participant characteristics (Population; matches Table 1) -----------------------

age_mean <- mean(df$age, na.rm = TRUE)
age_sd   <- sd(df$age, na.rm = TRUE)

share_female       <- mean(df$gender == "Female", na.rm = TRUE)
share_male         <- mean(df$gender == "Male", na.rm = TRUE)
share_gender_other <- 1 - share_female - share_male  # non-binary, self-described, or declined

# education_num is NA for "Prefer not to say", so the base is those who answered
share_four_year_degree <- mean(df$education_num >= 5, na.rm = TRUE)

# dietary restriction: the item was optional, so the base is those who answered
share_diet_restriction  <- mean(df$diet_any, na.rm = TRUE)
diet_restriction_by_arm <- tapply(df$diet_any, df$condition, mean, na.rm = TRUE)
share_diet_restriction_t4        <- diet_restriction_by_arm[["T4"]]
share_diet_restriction_other_min <- min(diet_restriction_by_arm[names(diet_restriction_by_arm) != "T4"])
share_diet_restriction_other_max <- max(diet_restriction_by_arm[names(diet_restriction_by_arm) != "T4"])
p_diet_restriction_balance       <- balance_p_value(df, "diet_any")

# Headline findings (Introduction) ------------------------------------------------

uptake_effects <- df |> sum_lm_robust(chose_veg, condition, dgts = 10)
uptake_effect <- function(arm) uptake_effects$estimate[uptake_effects$term == paste0("condition", arm)]
uptake_effect_t1 <- uptake_effect("T1")
uptake_effect_t2 <- uptake_effect("T2")
uptake_effect_t3 <- uptake_effect("T3")
uptake_effect_t4 <- uptake_effect("T4")

t2 <- filter(df, condition == "T2")
share_t2_misrecalled_meal       <- mean(t2$manip_ok == 0L, na.rm = TRUE)
share_t2_dissatisfied_meal      <- mean(t2$dissat_chosen, na.rm = TRUE)
share_t2_dissatisfied_setup     <- mean(t2$dissat_presentation, na.rm = TRUE)

# dissatisfaction with how the choices were presented, each arm vs. control
setup_effects <- df |> sum_lm_robust(dissat_presentation, condition, dgts = 10)
setup_effect <- function(arm) setup_effects$estimate[setup_effects$term == paste0("condition", arm)]
setup_dissatisfaction_effect_t1 <- setup_effect("T1")
setup_dissatisfaction_effect_t3 <- setup_effect("T3")
setup_dissatisfaction_effect_t4 <- setup_effect("T4")

# Analysis section -----------------------------------------------------------------

# family-wise error across the four H1 tests if no default had any effect
h1_familywise_error <- 1 - (1 - alpha)^length(h1_thresholds)

# the per-arm numbers in the registration, which the paper presents as predicted ranks
predicted_uptake_gain <- h1_thresholds

# planning assumptions behind the registered power analysis (AEA registry, July 2026)
planned_n_per_arm             <- 750
power_assumed_n_per_arm       <- 712   # registry: ~3,560 expected after attention-check exclusions, / 5 arms
power_assumed_control_uptake  <- 0.20
power_assumed_effect          <- 0.10
registered_power <- power.prop.test(n = power_assumed_n_per_arm, p1 = power_assumed_control_uptake,
                                    p2 = power_assumed_control_uptake + power_assumed_effect,
                                    sig.level = alpha)$power

# smallest effect of interest in the team's planning notes (meeting of 2026-01-08)
planning_smallest_effect_of_interest <- 0.05

# minimum detectable effect at 80% power, given the realized sample and control uptake
control_uptake <- mean(df$chose_veg[df$condition == "Control"])
realized_mde <- power.prop.test(n = n_analyzed_arm_min, p1 = control_uptake, power = 0.80,
                                sig.level = alpha)$p2 - control_uptake

# power to detect the smallest effect of interest (5 pp), given the realized sample and control uptake
realized_power_at_sesoi <- power.prop.test(n = n_analyzed_arm_min, p1 = control_uptake,
                                           p2 = control_uptake + planning_smallest_effect_of_interest,
                                           sig.level = alpha)$power
realized_mde_90 <- power.prop.test(n = n_analyzed_arm_min, p1 = control_uptake, power = 0.90,
                                   sig.level = alpha)$p2 - control_uptake
