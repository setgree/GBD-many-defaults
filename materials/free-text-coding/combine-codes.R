# Join the hand codes (codes-*.csv) to comments.csv, check them, and write coded.csv:
# one row per participant who wrote a comment, with response_id, arm, meal, ratings,
# the comment, the codes as a string, and one logical column per code.
# Run from the repo root after export-comments.R.
suppressMessages(library(dplyr))
suppressMessages(library(readr))
suppressMessages(library(tidyr))
dir <- "./materials/free-text-coding"

comments <- read_csv(file.path(dir, "comments.csv"), show_col_types = FALSE)
codes <- list.files(dir, pattern = "^codes-\\d+\\.csv$", full.names = TRUE) |>
  lapply(read_csv, col_types = "ic") |> bind_rows()

codebook <- readLines(file.path(dir, "codebook.md"))
valid <- sub("^- `([a-z_]+)`.*", "\\1", grep("^- `[a-z_]+`", codebook, value = TRUE))

# Checks: every non-trivial comment coded exactly once, every code in the codebook
to_code <- comments$comment_id[!comments$trivial]
stopifnot(!anyDuplicated(codes$comment_id))
missing <- setdiff(to_code, codes$comment_id)
extra   <- setdiff(codes$comment_id, to_code)
if (length(missing) || length(extra)) stop("uncoded: ", toString(missing), "; unknown ids: ", toString(extra))
used <- unique(unlist(strsplit(codes$codes, ";")))
if (length(setdiff(used, valid))) stop("codes not in codebook: ", toString(setdiff(used, valid)))

coded <- comments |>
  left_join(codes, by = "comment_id") |>
  mutate(codes = ifelse(trivial, "nothing", codes))
for (k in valid) coded[[k]] <- vapply(strsplit(coded$codes, ";"), \(x) k %in% x, logical(1))
write_csv(coded, file.path(dir, "coded.csv"))

cat("coded comments:", nrow(coded), "| codes used:", length(used), "of", length(valid), "\n\n")
counts <- coded |> group_by(condition) |> summarise(across(all_of(valid), sum), .groups = "drop") |>
  pivot_longer(-condition, names_to = "code") |> pivot_wider(names_from = condition) |>
  mutate(total = rowSums(across(-code))) |> arrange(desc(total))
print(as.data.frame(counts))
