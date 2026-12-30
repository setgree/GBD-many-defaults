# Second-pass audit: write every coded comment grouped by code, so each code's members
# can be read together for fit. Run from the repo root after combine-codes.R.
suppressMessages(library(dplyr))
suppressMessages(library(readr))
dir <- "./materials/free-text-coding"
coded <- read_csv(file.path(dir, "coded.csv"), show_col_types = FALSE) |> filter(!trivial)
codebook <- readLines(file.path(dir, "codebook.md"))
valid <- sub("^- `([a-z_]+)`.*", "\\1", grep("^- `[a-z_]+`", codebook, value = TRUE))
out <- character(0)
for (k in valid) {
  m <- coded[coded[[k]], ]
  out <- c(out, sprintf("\n=== %s (%d) ===", k, nrow(m)),
           with(m, sprintf("%d|%s|%s|%d/%d/%d|%s| %s", comment_id, condition, meal, sat_meal, sat_choices,
                           sat_presentation, codes, gsub("[\r\n]+", " / ", comment))))
}
writeLines(out, file.path(dir, "audit-by-code.txt"))
