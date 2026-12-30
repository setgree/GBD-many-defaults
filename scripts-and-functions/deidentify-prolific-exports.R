# De-identify the raw Qualtrics and Prolific exports.
#
# Raw exports carry Prolific IDs, so they live in data/private/, which is
# gitignored. Only the de-identified copies this script writes to data/ are
# committed. The approved protocol (Stanford eProtocol #85867) promises an
# anonymous survey and says collaborators see only anonymized data.
#
# What the script removes or blurs:
#   1. Survey responses from anyone who returned the study, timed out, was
#      rejected, or revoked consent (Prolific asks researchers to discard those).
#   2. The Prolific ID item. Its export tag (Q24) collides with the presentation-
#      satisfaction item, so it is found by question text, not by tag.
#   3. Qualtrics' ResponseId, which is a key back to the identified record in the
#      survey owner's account. Replaced with a random string that cannot be
#      traced to the original.
#   4. Exact timestamps, which someone with access to the Prolific dashboard could
#      match to submission times. Cut to the date.
#   5. Row order, which follows submission order. Shuffled.
#   6. From the Prolific export: Submission id, Participant id, Total approvals
#      (a participant's lifetime approval count, nearly unique), and Completion code
#      (free text). Timestamps cut to the date, rows shuffled.
#
# Usage: Rscript scripts-and-functions/deidentify-prolific-exports.R \
#          <raw_qualtrics.csv> <raw_prolific.csv>
# Defaults to the main-study files in data/private/.

library(readr)
library(dplyr, warn.conflicts = F)

args <- commandArgs(trailingOnly = TRUE)
raw_survey_path      <- if (length(args) >= 1) args[1] else "./data/private/GBD_defaults_survey_data_RAW.csv"
raw_recruitment_path <- if (length(args) >= 2) args[2] else "./data/private/GBD_defaults_recruitment_data_RAW.csv"
clean_survey_path      <- "./data/GBD_defaults_survey_data.csv"
clean_recruitment_path <- "./data/GBD_defaults_recruitment_data.csv"

set.seed(11111988)

random_id <- function(n) {
  replicate(n, paste0("R_", paste(sample(c(letters, LETTERS, 0:9), 15, TRUE), collapse = "")))
}
to_date <- function(timestamp) substr(timestamp, 1, 10)

# Qualtrics exports have three header rows: export tags, question text, import IDs
raw_survey    <- read_csv(raw_survey_path, col_names = FALSE, col_types = cols(.default = "c"))
header_rows   <- raw_survey[1:3, ]
column_names  <- unlist(header_rows[1, ])
question_text <- unlist(header_rows[2, ])
survey        <- raw_survey[-(1:3), ]

raw_recruitment <- read_csv(raw_recruitment_path, col_types = cols(.default = "c"))

withdrawn_ids <- raw_recruitment |>
  filter(Status %in% c("RETURNED", "TIMED-OUT", "REJECTED") |
           Sex == "CONSENT_REVOKED") |>
  pull(`Participant id`)

prolific_id_column <- which(question_text == "Please enter your Prolific ID.")
if (length(prolific_id_column) == 1) {
  is_withdrawn <- unlist(survey[, prolific_id_column]) %in% withdrawn_ids
  message(sum(is_withdrawn), " survey response(s) from withdrawn participants dropped")
  survey       <- survey[!is_withdrawn, -prolific_id_column]
  header_rows  <- header_rows[, -prolific_id_column]
  column_names <- column_names[-prolific_id_column]
} else {
  message("No Prolific ID item found in the survey export")
}

names(survey) <- column_names
survey <- survey |>
  mutate(ResponseId   = random_id(n()),
         StartDate    = to_date(StartDate),
         EndDate      = to_date(EndDate),
         RecordedDate = to_date(RecordedDate)) |>
  slice_sample(prop = 1)

write_csv(header_rows, clean_survey_path, col_names = FALSE, na = "")
write_csv(survey, clean_survey_path, col_names = FALSE, na = "", append = TRUE)

raw_recruitment |>
  select(-`Submission id`, -`Participant id`, -`Total approvals`, -`Completion code`) |>
  mutate(across(c(`Started at`, `Completed at`, `Reviewed at`, `Archived at`), to_date)) |>
  slice_sample(prop = 1) |>
  write_csv(clean_recruitment_path, na = "")
