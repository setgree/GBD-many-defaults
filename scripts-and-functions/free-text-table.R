#' Table 5: themes in answers to the final open-ended question ("Is there anything else
#' you'd like to tell us?"), by arm. Not pre-registered.
#' Every comment was read and coded; the codebook, the codes, and the scripts that combine
#' them are in materials/free-text-coding/ (see the free-text supplement). This script
#' groups those codes into the five themes the paper discusses.
#' Expects df (load-survey-data.R) and materials/free-text-coding/coded.csv (combine-codes.R).
#' Output: `table_5`, a data frame ready for knitr::kable(), `free_text_coded` (one row per
#' participant, a logical column per theme), and `free_text_counts` (counts by arm).

free_text_themes <- list(
  "Complained about the food (options, spice, cilantro, the menu)" =
    c("more_options", "spicy", "cilantro", "cant_eat", "dislikes_menu"),
  "Confusion or the checkbox mechanism" = c("checkbox", "wrong_meal"),
  "Commented on the default" = c("noticed_default", "disliked_default", "liked_default", "presentation_moved"),
  "Pressure, guilt, or objection to the message" = c("felt_steered", "message_objection"),
  "Guessed the study's purpose" = "guessed"
)

comment_codes <- read_csv("./materials/free-text-coding/coded.csv", show_col_types = FALSE) |>
  select(response_id, all_of(unique(unlist(free_text_themes))))
stopifnot(all(comment_codes$response_id %in% df$response_id))

free_text_coded <- df |>
  transmute(response_id, condition, chose_veg,
            comment = tolower(trimws(coalesce(free_text, ""))),
            wrote = comment != "") |>
  left_join(comment_codes, by = "response_id") |>
  mutate(across(all_of(unique(unlist(free_text_themes))), \(x) coalesce(x, FALSE)))
stopifnot(sum(free_text_coded$wrote) == nrow(comment_codes))  # every comment was coded
for (theme in names(free_text_themes)) {
  free_text_coded[[theme]] <- Reduce(`|`, free_text_coded[free_text_themes[[theme]]])
}

free_text_counts <- free_text_coded |>
  group_by(condition) |>
  summarise(n = n(), `Wrote a comment` = sum(wrote),
            across(all_of(names(free_text_themes)), sum), .groups = "drop")

count_cell <- function(k, n) ifelse(k == 0, "0", sprintf("%d (%.1f%%)", k, 100 * k / n))

table_5 <- free_text_counts |>
  mutate(across(-c(condition, n), \(k) count_cell(k, n)), n = fmt_n(n)) |>
  mutate(condition = sub("^T(\\d)$", "Treatment \\1", as.character(condition))) |>
  pivot_longer(-condition, names_to = "Theme") |>
  pivot_wider(names_from = condition, values_from = value)

# Numbers cited in the prose
free_text_share <- free_text_counts |> mutate(across(-c(condition, n), \(k) k / n))
theme_count <- function(theme, arms = levels(df$condition)) {
  sum(free_text_counts[[theme]][free_text_counts$condition %in% arms])
}
ft_wrote_min       <- min(free_text_share$`Wrote a comment`)
ft_wrote_max       <- max(free_text_share$`Wrote a comment`)
ft_menu_min        <- min(free_text_share$`Complained about the food (options, spice, cilantro, the menu)`)
ft_menu_max        <- max(free_text_share$`Complained about the food (options, spice, cilantro, the menu)`)
ft_confusion_t2    <- theme_count("Confusion or the checkbox mechanism", "T2")
ft_confusion_total <- theme_count("Confusion or the checkbox mechanism")
ft_pressure_t3     <- theme_count("Pressure, guilt, or objection to the message", "T3")
ft_pressure_t4     <- theme_count("Pressure, guilt, or objection to the message", "T4")
ft_pressure_framed <- ft_pressure_t3 + ft_pressure_t4
ft_pressure_total  <- theme_count("Pressure, guilt, or objection to the message")
ft_default_max     <- max(free_text_share$`Commented on the default`)
ft_guessed_total   <- theme_count("Guessed the study's purpose")
ft_guessed_chicken <- with(free_text_coded, sum(`Guessed the study's purpose` & chose_veg == 0L))
# Treatment 2 participants who chose tofu and said they saw only one option (no code for
# this; found by keyword and read)
ft_t2_one_option   <- with(free_text_coded, sum(condition == "T2" & chose_veg == 1L &
  grepl("only saw one|only one option|appeared to be only one|wasn.t another option", comment)))
