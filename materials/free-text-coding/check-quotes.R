#' Verify every quote in the supplement against the data, and list the quoted comments.
#' Every quote in the Rmd is written as "text" [ARM, meal]. check_quotes() looks for the
#' text among the comments from that arm and meal, and stops the render unless exactly one
#' participant's comment contains it. It also stops if an [ARM, meal] tag has no parsable
#' quote before it, or if a response ID appears anywhere in the text.
#' Quote marks and runs of spaces are normalized; a "..." in a quote matches any gap.
#' A quote may open with a bracketed letter whose case was changed ("[d]idn't" for "Didn't").
#' Expects `coded` (supplement-numbers.R). Returns the table of quoted comments.

normalize_text <- function(x) {
  x <- gsub("[\u2018\u2019\u201C\u201D'\"]", "'", x)
  gsub("\\s+", " ", trimws(x))
}

# TRUE if the pieces of a quote (split on "...") appear in order in a comment
contains_quote <- function(comment, quote) {
  comment <- normalize_text(comment)
  # "[d]idn't": restore the capital the participant wrote
  quote <- sub("^\\[([a-z])\\]", "\\U\\1", quote, perl = TRUE)
  pieces <- trimws(strsplit(normalize_text(quote), "...", fixed = TRUE)[[1]])
  pieces <- pieces[pieces != ""]
  pos <- 1
  for (p in pieces) {
    found <- regexpr(p, substring(comment, pos), fixed = TRUE)
    if (found < 0) return(FALSE)
    pos <- pos + found + nchar(p) - 1
  }
  TRUE
}

check_quotes <- function(rmd_path) {
  src <- paste(readLines(rmd_path, warn = FALSE), collapse = "\n")
  src <- gsub("(?s)```\\{r.*?\n```", "", src, perl = TRUE)  # drop code chunks
  src <- gsub("`r [^`]*`", "", src)                          # drop inline R
  src <- sub("(?s)^---.*?\n---", "", src, perl = TRUE)       # drop the YAML header
  if (grepl("R_[A-Za-z0-9]{10,}", src)) stop("A response ID appears in the text.")

  pattern <- "\"([^\"]+)\"\\s*\\[(Control|T[1-4]), (tofu|chicken)\\]"
  hits <- regmatches(src, gregexpr(pattern, src, perl = TRUE))[[1]]
  parts <- regmatches(hits, regexec(pattern, hits, perl = TRUE))
  quotes <- data.frame(quote = sapply(parts, `[`, 2), arm = sapply(parts, `[`, 3),
                       meal = sapply(parts, `[`, 4))
  n_tags <- length(regmatches(src, gregexpr("\\[(Control|T[1-4]), (tofu|chicken)\\]", src))[[1]])
  if (n_tags != nrow(quotes)) stop("Some [arm, meal] tags are not attached to a parsable quote.")

  problems <- character(0)
  quotes$comment_id <- NA_integer_
  for (i in seq_len(nrow(quotes))) {
    pool <- coded[as.character(coded$condition) == quotes$arm[i] & tolower(coded$meal) == quotes$meal[i], ]
    match <- pool$comment_id[vapply(pool$comment, contains_quote, logical(1), quote = quotes$quote[i])]
    if (length(match) == 1) quotes$comment_id[i] <- match
    else problems <- c(problems, sprintf("[%s, %s] \"%s\": %d matching comments",
                                         quotes$arm[i], quotes$meal[i], quotes$quote[i], length(match)))
  }
  if (length(problems)) stop("Quote check failed:\n", paste(problems, collapse = "\n"))

  coded |> filter(comment_id %in% quotes$comment_id) |>
    arrange(condition, meal, comment_id) |>
    transmute(Arm = as.character(condition), Meal = meal,
              `Satisfaction (meal/choices/presentation)` = paste(sat_meal, sat_choices, sat_presentation, sep = "/"),
              Comment = gsub("[\r\n]+", " / ", comment))
}
