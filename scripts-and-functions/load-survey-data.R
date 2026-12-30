# Read the de-identified Qualtrics export into the analysis variables documented
# in data/GBD_defaults_codebook.md. For real data, run
# deidentify-prolific-exports.R first.
#
# Three features of the Qualtrics export this handles:
#   1. Qualtrics may export choice TEXT rather than numeric codes. Each item is
#      mapped back to its QSF choice ID here, so the numeric conventions in the
#      codebook hold. A numeric-values export also works: codes pass through unchanged.
#   2. Q10 is a Yes/No item; the free-text restriction lives in Q10_1_TEXT.
#   3. The export has two header rows below the column names (question text and
#      import IDs), dropped on read.
#
# Produces df_raw (all responses), df (analytic sample: Finished and consented),
# and df_attentive (df restricted to those who passed the attention check, for the
# robustness check).

library(readr)
library(dplyr, warn.conflicts = F)

# Which export to read. Set `data_source` before sourcing this script:
#   "simulated" (default) = simulated dataset, shaped exactly like the real export
#   "real"                = the main-study export, once it exists
if (!exists("data_source")) data_source <- "simulated"
survey_data_path <- switch(data_source,
  simulated = "./data/GBD_defaults_simulated_survey_data.csv",
  real      = "./data/GBD_defaults_survey_data.csv")

export_raw <- read_csv(survey_data_path, col_types = cols(.default = "c"))[-(1:2), ]

# Map a response to its QSF choice ID: by label if text was exported, else as-is.
label_to_code <- function(x, labels) {
  code_from_label <- match(x, labels)
  code_from_number <- suppressWarnings(as.integer(x))
  ifelse(!is.na(code_from_label), code_from_label, code_from_number)
}

# Meal items carry long ingredient lists; their labels start with the meal name.
meal_to_code <- function(x, tofu_code, chicken_code) {
  case_when(
    startsWith(x, "Tofu")    ~ tofu_code,
    startsWith(x, "Chicken") ~ chicken_code,
    TRUE                     ~ suppressWarnings(as.integer(x))
  )
}

agreement_labels <- c("Strongly agree", "Somewhat agree", "Neither agree nor disagree",
                      "Somewhat disagree", "Strongly disagree")
satisfaction_labels <- c("Extremely dissatisfied", "Somewhat dissatisfied",
                         "Neither satisfied nor dissatisfied", "Somewhat satisfied",
                         "Extremely satisfied")
education_labels <- c("Less than high school", "High school diploma or GED", "Some college",
                      "2 year degree", "4 year degree", "Graduate degree", "Prefer not to say")
consent_labels <- c("I agree to participate", "I do not agree to participate")
diet_labels    <- c("Yes (Please specify)", "No")

df_raw <- export_raw |>
  transmute(
    response_id      = ResponseId,
    finished         = toupper(Finished) %in% c("TRUE", "1"),
    condition        = factor(condition, levels = c("Control", "T1", "T2", "T3", "T4")),
    consent          = as.integer(label_to_code(consent, consent_labels) == 1L),
    attn_response    = label_to_code(attn_response, agreement_labels),
    age              = as.integer(Q6),
    gender           = Q7,
    education_code   = label_to_code(Q8, education_labels),
    state            = Q1,
    diet_any         = as.integer(label_to_code(Q10, diet_labels) == 1L),
    diet_text        = Q10_1_TEXT,
    # radio arms: 1 = Tofu, 2 = Chicken; T2 checkbox: 1 = Tofu, blank = Chicken
    choice_control   = meal_to_code(Q13, 1L, 2L),
    choice_t1        = meal_to_code(Q15, 1L, 2L),
    choice_t2        = meal_to_code(Q17, 1L, NA_integer_),
    choice_t3        = meal_to_code(Q19, 1L, 2L),
    choice_t4        = meal_to_code(Q27, 1L, 2L),
    sat_chosen       = label_to_code(Q21, satisfaction_labels),
    sat_choices      = label_to_code(Q26, satisfaction_labels),
    sat_presentation = label_to_code(Q24, satisfaction_labels),
    manip_code       = meal_to_code(Q20, 2L, 1L),  # Q20 is 1 = Chicken, 2 = Tofu
    norms_estimate   = as.integer(Q22_1),
    free_text        = Q25
  ) |>
  mutate(
    attn_pass     = as.integer(attn_response == 5L),
    education     = factor(education_labels[education_code], levels = education_labels),
    education_num = ifelse(education_code == 7L, NA_integer_, education_code),
    # T2: box checked (== 1) = Tofu; BLANK = opted out to Chicken = 0 (NOT missing)
    chose_veg = case_when(
      condition == "Control" ~ as.integer(choice_control == 1L),
      condition == "T1"      ~ as.integer(choice_t1 == 1L),
      condition == "T2"      ~ as.integer(!is.na(choice_t2) & choice_t2 == 1L),
      condition == "T3"      ~ as.integer(choice_t3 == 1L),
      condition == "T4"      ~ as.integer(choice_t4 == 1L)
    ),
    meal_chosen = factor(ifelse(chose_veg == 1L, "Tofu", "Chicken"),
                         levels = c("Chicken", "Tofu")),
    manip_meal  = factor(ifelse(manip_code == 2L, "Tofu", "Chicken"),
                         levels = c("Chicken", "Tofu")),
    manip_ok    = as.integer((manip_code == 2L & chose_veg == 1L) |
                             (manip_code == 1L & chose_veg == 0L)),
    dissat_chosen       = as.integer(sat_chosen       <= 2L),
    dissat_choices      = as.integer(sat_choices      <= 2L),
    dissat_presentation = as.integer(sat_presentation <= 2L)
  )

df <- filter(df_raw, finished, consent == 1L)
df_attentive <- filter(df, attn_pass == 1L)
