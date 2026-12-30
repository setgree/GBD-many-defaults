#' Table 1: every pre-treatment characteristic the survey collected, by arm, with one
#' joint test across arms per characteristic. Continuous and binary characteristics:
#' balance_p_value() (HC2 F-test of the characteristic on arm). Categorical
#' characteristics (gender, education, region): chi-square test of the arm-by-category
#' table. Expects `df` (the analytic sample) from load-survey-data.R.
#' Output: `table_1`, a data frame ready for knitr::kable().

census_region <- c(setNames(as.character(state.region), state.name), "District of Columbia" = "South")
census_region[census_region == "North Central"] <- "Midwest"

balance_data <- df |>
  mutate(female = as.integer(gender == "Female"),
         gender_group = case_when(gender == "Female" ~ "Female",
                                  gender == "Male" ~ "Male",
                                  !is.na(gender) ~ "Non-binary, self-described, or declined"),
         education_group = case_when(education_num <= 2 ~ "High school or less",
                                     education_num == 3 ~ "Some college",
                                     education_num == 4 ~ "Two-year degree",
                                     education_num == 5 ~ "Four-year degree",
                                     education_num == 6 ~ "Graduate degree"),
         region = census_region[state])

arms <- c("Control", "T1", "T2", "T3", "T4")
indent <- function(x) paste0("   ", x)

# one row per arm-level statistic, columns = arms
arm_row <- function(label, statistic, p = "") {
  values <- sapply(arms, \(arm) statistic(filter(balance_data, condition == arm)))
  tibble(Characteristic = label, !!!as.list(values), `Joint p` = p)
}

# a categorical characteristic: a header row carrying the chi-square p, then one row per level (%)
categorical_rows <- function(label, variable, levels) {
  p <- chisq.test(table(balance_data[[variable]], balance_data$condition))$p.value
  bind_rows(
    tibble(Characteristic = label, `Joint p` = fmt_p_value(p)),
    bind_rows(lapply(levels, \(level) arm_row(indent(level), \(d)
      sprintf("%.1f", 100 * mean(d[[variable]] == level, na.rm = TRUE)))))
  )
}

percent_of <- function(variable) \(d) sprintf("%.1f", 100 * mean(d[[variable]], na.rm = TRUE))

table_1 <- bind_rows(
  arm_row("n", \(d) as.character(nrow(d))),
  arm_row("Age, mean (SD)", \(d) sprintf("%.1f (%.1f)", mean(d$age, na.rm = TRUE), sd(d$age, na.rm = TRUE)),
          fmt_p_value(balance_p_value(balance_data, "age"))),
  categorical_rows("Gender (%)", "gender_group",
                   c("Female", "Male", "Non-binary, self-described, or declined")),
  categorical_rows("Education (%)", "education_group",
                   c("High school or less", "Some college", "Two-year degree",
                     "Four-year degree", "Graduate degree")),
  categorical_rows("Region (%)", "region", c("Northeast", "Midwest", "South", "West")),
  arm_row("Reports a dietary restriction (%)", percent_of("diet_any"),
          fmt_p_value(balance_p_value(balance_data, "diet_any"))),
  arm_row("Passed the attention check (%)", percent_of("attn_pass"),
          fmt_p_value(balance_p_value(balance_data, "attn_pass")))
) |>
  mutate(across(everything(), \(x) coalesce(x, ""))) |>
  rename(`Treatment 1` = T1, `Treatment 2` = T2, `Treatment 3` = T3, `Treatment 4` = T4)
