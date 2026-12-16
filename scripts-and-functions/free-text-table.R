#' Table 5: themes in answers to the final open-ended question ("Is there anything else
#' you'd like to tell us?"), by arm. Not pre-registered.
#' Each comment is coded for five themes by keyword search. Every match in the four
#' smaller themes was read and the patterns were tightened until none were false; about one
#' in ten menu matches is still false (e.g., "I'll always pick meat over other options").
#' Comments that express a theme in other words are missed, so the counts are lower bounds.
#' Expects df (load-survey-data.R).
#' Output: `table_5`, a data frame ready for knitr::kable(), `free_text_coded` (one row per
#' participant, a logical column per theme), and `free_text_counts` (counts by arm).

free_text_themes <- list(
  "Complained about the menu (variety, spice, cilantro)" = paste0(
    "variet|limited|more (meal )?(option|choice|selection)|other (option|choice)|",
    "another (option|choice|meal|protein)|third option|(3|three) (option|choice)|",
    "at least (3|three|two|2|one more)|more than (2|two|one)|only (two|2|one) (option|choice|thing)|",
    "two is|lack of (choice|variety)|not (much|many|enough|a lot of) (of a )?(choice|selection|option|variety)|",
    "wider|beef|pork|fish|seafood|salmon|shrimp|pizza|salad|pasta|bring my own|pack my own|door ?dash|",
    "spic|jalape|jalene|sriracha|siracha|sirracha|sriacha|hot sauce|cilantro|mild"),
  "Confusion or the checkbox mechanism" = paste0(
    "confus|unclear|unlear|misread|misclick|mis-click|accidental|meant to select|trick|only saw one|",
    "appeared to be only one|wasn.t another option|thinking i was|by the time i realized|wording was|",
    "don.t read instructions|two check ?boxes|uncheck|unclick|both options (weren|available)|",
    "both options at the same time"),
  "Mentioned the default or pre-selection" = paste0(
    "pre-?select|preselect|already selected|default|was checked|tofu meal checked|main option|",
    "main choice|afterthought|special request|the preferred choice|treated as the default"),
  "Pressure, guilt, or objection to the message" = paste0(
    "pressur|guilt|push|manipul|lectur|virtue|judg|slanted the choice|propaganda|political|",
    "trying to (get|make)|wanted me to|felt compelled|didn.t want (to trouble|you to)|",
    "inviting people to disagree|choose for me|eco friendly junk|less influenced|",
    "encourage that selection|feel resentful"),
  "Guessed the study's purpose" =
    "part of the study|another version|by design|deliberately|this is what the study|what the study is about|purpose"
)
# Two comments match the confusion patterns but describe misclicks on other questions
# (the attention check, a satisfaction item), not the meal choice.
confusion_exclusions <- "attn check|extremely dissatisfied"

free_text_coded <- df |>
  transmute(condition, chose_veg,
            comment = tolower(trimws(coalesce(free_text, ""))),
            wrote = comment != "")
for (theme in names(free_text_themes)) {
  free_text_coded[[theme]] <- grepl(free_text_themes[[theme]], free_text_coded$comment, perl = TRUE)
}
free_text_coded[["Confusion or the checkbox mechanism"]] <-
  free_text_coded[["Confusion or the checkbox mechanism"]] &
  !grepl(confusion_exclusions, free_text_coded$comment, perl = TRUE)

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
ft_menu_min        <- min(free_text_share$`Complained about the menu (variety, spice, cilantro)`)
ft_menu_max        <- max(free_text_share$`Complained about the menu (variety, spice, cilantro)`)
ft_confusion_t2    <- theme_count("Confusion or the checkbox mechanism", "T2")
ft_confusion_total <- theme_count("Confusion or the checkbox mechanism")
ft_pressure_t3     <- theme_count("Pressure, guilt, or objection to the message", "T3")
ft_pressure_t4     <- theme_count("Pressure, guilt, or objection to the message", "T4")
ft_pressure_framed <- ft_pressure_t3 + ft_pressure_t4
ft_pressure_total  <- theme_count("Pressure, guilt, or objection to the message")
ft_default_max     <- max(free_text_share$`Mentioned the default or pre-selection`)
ft_guessed_total   <- theme_count("Guessed the study's purpose")
ft_guessed_chicken <- with(free_text_coded, sum(`Guessed the study's purpose` & chose_veg == 0L))
# Treatment 2 participants who chose tofu and said they saw only one option
ft_t2_one_option   <- with(free_text_coded, sum(condition == "T2" & chose_veg == 1L &
  grepl("only saw one|only one option|appeared to be only one|wasn.t another option", comment)))
