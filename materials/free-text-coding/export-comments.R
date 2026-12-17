# Export every Q25 comment with its response ID, for hand coding.
# Run from the repo root: Rscript materials/free-text-coding/export-comments.R
# Writes comments.csv (one row per participant who wrote anything) and
# batch-*.txt (the non-trivial comments, ~150 per file, for reading).
suppressMessages(library(dplyr))
suppressMessages(library(readr))
data_source <- "real"
source("./scripts-and-functions/load-survey-data.R")
out_dir <- "./materials/free-text-coding"

# A comment is "trivial" only if the whole comment is one of these stock phrases.
trivial_pattern <- paste0(
  "^(no|nope|none|nothing|n/?a|na|nil|nada|no thanks?( you)?|nothing( else)?( to add)?|",
  "thanks?( you)?( so much| very much)?|ty|no,? thank you|no,? thanks|not really|nothing at this time|",
  "no comments?|good|ok|okay|no,? nothing|nothing,? thank you|not at this time)[.!,]*$")

comments <- df |>
  mutate(comment = trimws(coalesce(free_text, ""))) |>
  filter(comment != "") |>
  mutate(trivial = grepl(trivial_pattern, tolower(comment), perl = TRUE)) |>
  arrange(trivial, condition, meal_chosen, response_id) |>
  mutate(comment_id = row_number()) |>
  select(comment_id, response_id, condition, meal = meal_chosen, recall_ok = manip_ok,
         sat_meal = sat_chosen, sat_choices, sat_presentation, trivial, comment)
write_csv(comments, file.path(out_dir, "comments.csv"))

cat("comments:", nrow(comments), " trivial:", sum(comments$trivial),
    " to code:", sum(!comments$trivial), "\n")
cat("\nDistinct trivial comments (verify none says anything):\n")
print(as.data.frame(count(comments |> filter(trivial), txt = tolower(comment), sort = TRUE)))

to_code <- filter(comments, !trivial)
batches <- split(to_code, ceiling(seq_len(nrow(to_code)) / 150))
for (i in seq_along(batches)) {
  b <- batches[[i]]
  writeLines(with(b, sprintf("%d|%s|%s|recall=%s|sat=%s/%s/%s| %s", comment_id, condition, meal,
                             recall_ok, sat_meal, sat_choices, sat_presentation,
                             gsub("[\r\n]+", " / ", comment))),
             file.path(out_dir, sprintf("batch-%d.txt", i)))
}
cat("batches:", length(batches), "\n")
