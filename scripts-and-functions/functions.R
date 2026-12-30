gcp <- function(message = "update") {
  system("git add .")
  system(paste("git commit -m", shQuote(message)))
  system("git push")
}

# Tidy lm_robust output into a clean kable-ready table
tidy_lm <- function(m, digits = 4) {
  tidy(m) |>
    select(term, estimate, std.error, p.value) |>
    mutate(across(c(estimate, std.error), \(x) round(x, digits)),
           p.value = formatC(p.value, format = "g", digits = 3))
}

# Wilson CI: returns named vector c(est, lo, hi)
wilson_ci <- function(x, n, conf = 0.95) {
  z  <- qnorm(1 - (1 - conf) / 2)
  p  <- x / n; d <- 1 + z^2 / n
  ct <- (p + z^2 / (2 * n)) / d
  mg <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / d
  c(est = p, lo = ct - mg, hi = ct + mg)
}

# Extract interaction p-values from an lm_robust model for heterogeneous treatment effects
hte_pvals <- function(m, label) {
  tidy(m) |>
    filter(grepl(":", term)) |>
    select(term, p.value) |>
    mutate(p.value = round(p.value, 3), moderator = label)
}

# Formatting helpers for manuscript prose. Proportions in, printable strings out.
fmt_pct <- function(x, digits = 1) sprintf(paste0("%.", digits, "f%%"), 100 * x)

fmt_pp <- function(x, digits = 1) sprintf(paste0("%.", digits, "f"), 100 * x)

fmt_p <- function(p) ifelse(p < .001, "p < .001", sub("0\\.", ".", sprintf("p = %.3f", p)))

# A count with a thousands separator, e.g. 3796 -> "3,796"
fmt_n <- function(x) format(x, big.mark = ",")

# A number at fixed decimals, e.g. 16.0 stays "16.0" (round() would print "16")
fmt_num <- function(x, digits = 1) sprintf("%.*f", digits, x)

# A p value without the leading zero and without "p =", e.g. 0.0424 -> ".04"
fmt_p_value <- function(p, digits = 2) sub("^0", "", sprintf("%.*f", digits, p))

# A count in words, for small numbers and sentence starts, e.g. 24 -> "Twenty-four"
fmt_words <- function(x, capitalize = FALSE) {
  words <- as.character(english::english(x))
  if (capitalize) words <- paste0(toupper(substr(words, 1, 1)), substring(words, 2))
  words
}

# A count mid-sentence, APA style: zero through nine as words, 10 and above as numerals
fmt_count <- function(x) if (x < 10) fmt_words(x) else fmt_n(x)

# Treatment effect in percentage points with its CI and p, e.g. "12.2 pp. (99% CI [6.3, 18.1], p < .001)"
fmt_effect_pp <- function(est, lo, hi, p, level = "99") {
  sprintf("%s pp. (%s%% CI [%s, %s], %s)",
          fmt_pp(est), level, fmt_pp(lo), fmt_pp(hi), fmt_p(p))
}

# The same, from a list with estimate, ci_low, ci_high, p_value (see results-estimates.R)
fmt_effect <- function(effect) fmt_effect_pp(effect$estimate, effect$ci_low, effect$ci_high, effect$p_value)

# Proportion with Wilson CI, e.g. "19.9% (95% CI [17.1%, 22.9%])"
fmt_wilson <- function(est, lo, hi) {
  sprintf("%s (95%% CI [%s, %s])", fmt_pct(est), fmt_pct(lo), fmt_pct(hi))
}

# The same, from a list with rate, ci_low, ci_high (see results-estimates.R)
fmt_rate <- function(rate) fmt_wilson(rate$rate, rate$ci_low, rate$ci_high)

# Table cells at two decimals, from proportions: a share, e.g. "12.65% [10.46, 15.22]",
# and a difference in percentage points, e.g. "2.22 [-2.36, 6.80]"
rate_cell <- function(p, lo, hi) sprintf("%.2f%% [%.2f, %.2f]", 100 * p, 100 * lo, 100 * hi)
effect_cell <- function(est, lo, hi) sprintf("%.2f [%.2f, %.2f]", 100 * est, 100 * lo, 100 * hi)

# One-function files (MAP-reduction-meta style)
source("./scripts-and-functions/sum-lm-robust.R")
source("./scripts-and-functions/arm-proportions.R")
source("./scripts-and-functions/classify-diet.R")
source("./scripts-and-functions/balance-p-value.R")

# kable's pipe tables give each column a share of the page in proportion to its longest
# cell, and the Word file fixes those widths, so short columns (Arm, n) get too little
# room and break mid-word ("Treatm ent 1"). This caps each column's share at `cap`
# characters, never below its longest word, plus `pad` for cell padding; long cells
# such as "12.65% [10.46, 15.22]" then wrap at a space instead.
fit_columns <- function(k, cap = 14, pad = 2) {
  sep <- grep("^\\|(:?-+:?\\|)+$", k)[1]
  rows <- k[c(sep - 1, seq(sep + 1, length(k)))]
  cells <- lapply(strsplit(rows[startsWith(rows, "|")], "|", fixed = TRUE), \(x) trimws(x[-1]))
  longest_word <- sapply(seq_along(cells[[1]]), \(j)
    max(c(0, nchar(unlist(strsplit(sapply(cells, `[`, j), "\\s+"))))))
  segments <- strsplit(k[sep], "|", fixed = TRUE)[[1]][-1]
  widths <- pmax(longest_word, pmin(nchar(gsub(":", "", segments)), cap)) + pad
  k[sep] <- paste0("|", paste0(ifelse(startsWith(segments, ":"), ":", ""), strrep("-", widths),
                               ifelse(endsWith(segments, ":"), ":", ""), collapse = "|"), "|")
  k
}
