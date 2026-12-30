#' Numbers and tables for the free-text supplement. Expects df (load-survey-data.R)
#' and materials/free-text-coding/coded.csv (combine-codes.R).

coded <- read_csv("./materials/free-text-coding/coded.csv", show_col_types = FALSE) |>
  mutate(condition = factor(condition, levels = levels(df$condition)))
arms <- levels(df$condition)
arm_label <- c(Control = "Control", T1 = "T1", T2 = "T2", T3 = "T3", T4 = "T4")

food_codes <- c("more_options", "spicy", "cilantro", "cant_eat", "dislikes_menu", "tofu_negative",
                "same_dish", "unfamiliar_food", "wants_info")
# Complaints about the food itself (Theme 1); tofu and the shared sandwich have their own themes
food_complaint_codes <- c("more_options", "spicy", "cilantro", "cant_eat", "dislikes_menu")
presentation_codes <- c("checkbox", "wrong_meal", "noticed_default", "disliked_default", "felt_steered",
                        "liked_default", "presentation_moved", "message_objection", "message_approval",
                        "message_other", "inclusion_objection")
coded <- coded |>
  mutate(said = !nothing,
         any_food = if_any(all_of(food_codes)),
         food_complaint = if_any(all_of(food_complaint_codes)),
         # less_sustainable counts as a response to a message only where the message was about sustainability
         any_presentation = if_any(all_of(presentation_codes)) | (less_sustainable & condition == "T4"))

# Who wrote
n_total      <- nrow(df)
n_wrote      <- nrow(coded)
n_stock      <- sum(coded$trivial)
n_nothing_other <- sum(coded$nothing & !coded$trivial)
n_said       <- sum(coded$said)
wrote_share  <- coded |> count(condition) |>
  left_join(count(df, condition, name = "n_arm"), by = "condition") |> mutate(share = n / n_arm)
code_total <- function(code, arms_in = arms) sum(coded[[code]][coded$condition %in% arms_in])

# Theme 1: complaints about the food
n_food_complaint <- sum(coded$food_complaint)

# Dropped from Theme 1 (2026-12-17) to keep the theme to the food and examples.
# What the comments said about the dissatisfaction items. Among participants dissatisfied
# with their meal (rating <= 2) who wrote something beyond "no", most mentioned the food
# (dm_food of dm_n); dm_pres mentioned the presentation, most of them in T2, and dm_wrong_t2
# of those said they got a meal they did not intend. dm_mismatch praised the meal they rated
# extremely dissatisfying, so they probably read the scale backwards. Among those dissatisfied
# with the presentation, the share mentioning the presentation or a message ran T1 < T3 < T4 < T2
# (table_s2), and in the control group almost all mentioned the food instead.
# Weak because commenters chose to write, the cells are small, and nothing was pre-registered.
# To reproduce: print dm_n, dm_food, dm_pres, dm_pres_t2, dm_wrong_t2, dm_mismatch, table_s2.
n_any_presentation <- sum(coded$any_presentation)
dissat_meal <- coded |> filter(sat_meal <= 2, said)
dm_n        <- nrow(dissat_meal)
dm_food     <- sum(dissat_meal$any_food)
dm_pres     <- sum(dissat_meal$any_presentation)
dm_pres_t2  <- sum(dissat_meal$any_presentation & dissat_meal$condition == "T2")
dm_wrong_t2 <- sum(dissat_meal$wrong_meal & dissat_meal$condition == "T2")
dm_mismatch <- sum(dissat_meal$rating_mismatch)

control_dissat_pres   <- sum(df$condition == "Control" & df$dissat_presentation == 1)
control_dissat_pres_share <- control_dissat_pres / sum(df$condition == "Control")
dissat_pres <- coded |> filter(sat_presentation <= 2, said) |> group_by(condition) |>
  summarise(n = n(), food = sum(any_food), presentation = sum(any_presentation), .groups = "drop") |>
  mutate(food_share = food / n, presentation_share = presentation / n)
dp <- function(arm, col) dissat_pres[[col]][dissat_pres$condition == arm]

table_s2 <- df |> group_by(condition) |>
  summarise(arm_n = n(), dissatisfied = sum(dissat_presentation), .groups = "drop") |>
  left_join(dissat_pres, by = "condition") |>
  transmute(Arm = sub("^T(\\d)$", "Treatment \\1", as.character(condition)),
            `Dissatisfied with presentation` = sprintf("%d (%.1f%%)", dissatisfied, 100 * dissatisfied / arm_n),
            `Wrote something` = as.character(n),
            `Mentioned the food or menu` = sprintf("%d (%.0f%%)", food, 100 * food_share),
            `Mentioned the presentation or a message` = sprintf("%d (%.0f%%)", presentation, 100 * presentation_share))

# Theme 2: the checkbox
t2_said   <- sum(coded$said & coded$condition == "T2")
t2_format <- with(coded, sum(condition == "T2" & (checkbox | wrong_meal | disliked_default)))

# Theme 3: the default as a signal
noticed_outside_t2 <- with(coded, sum(condition != "T2" &
  (noticed_default | disliked_default | liked_default | felt_steered | presentation_moved)))
n_moved <- code_total("presentation_moved")

# Theme 4: comments that use the word "default"
said_default  <- grepl("default", coded$comment, ignore.case = TRUE)
n_default_word <- sum(said_default)
n_default_pos  <- sum(said_default & coded$liked_default)
n_default_neg  <- sum(said_default & coded$disliked_default)
stopifnot(!any(coded$liked_default & coded$disliked_default))

# Theme 4: the messages
msg <- function(code, arm) code_total(code, arm)
stopifnot(with(coded, all(meal[less_sustainable & condition == "T4"] == "Chicken")))  # prose says "who chose chicken"
ls_other <- code_total("less_sustainable", setdiff(arms, "T4"))

# Theme 5: tofu
chicken_said     <- with(coded, sum(meal == "Chicken" & said))
chicken_tofu_neg <- with(coded, sum(meal == "Chicken" & tofu_negative))
chicken_meat     <- with(coded, sum(meal == "Chicken" & prefers_meat))

# Table S1: every code by arm
code_labels <- c(
  more_options = "Wanted more or different options", dislikes_menu = "Disliked the menu in general",
  spicy = "Objected to the spice", cilantro = "Objected to cilantro",
  cant_eat = "Could not eat one or both meals", unfamiliar_food = "Did not know the dish or its ingredients",
  same_dish = "Noted the meals differed only in the protein", likes_food = "Liked the food",
  wants_info = "Asked for pictures, labels, or customization", liked_descriptions = "Praised the ingredient lists",
  tofu_negative = "Disliked, distrusted, or had never tried tofu", tofu_positive = "Liked tofu",
  prefers_meat = "Preferred chicken or meat in general", protein = "Cited protein",
  other_plant = "Wanted a different plant-based dish, or tofu in another dish",
  glad_veg_option = "Glad of a vegetarian option",
  checkbox = "Commented on the checkbox", wrong_meal = "Misread the choice or was unsure of their meal",
  noticed_default = "Noted that tofu was pre-selected", disliked_default = "Objected to tofu as the default",
  liked_default = "Liked tofu as the default", felt_steered = "Felt pushed or guilted toward tofu",
  presentation_moved = "Said the presentation moved them toward tofu",
  message_approval = "Approved of the message", message_objection = "Objected to the message",
  message_other = "Responded to the message in some other way",
  less_sustainable = "Said their choice was less sustainable",
  inclusion_objection = "Objected to accommodating dietary restrictions",
  guessed = "Guessed the study's purpose", free_meal = "Said the meal being free mattered",
  tried_new = "Chose tofu, or would, to try something new", rating_mismatch = "Comment contradicts their meal rating",
  survey = "Commented on the survey or thanked the researchers", other = "Other")
codebook_lines <- readLines("./materials/free-text-coding/codebook.md")
codebook_codes <- regmatches(codebook_lines, regexpr("(?<=^- `)[a-z_]+(?=`)", codebook_lines, perl = TRUE))
stopifnot(setequal(names(code_labels), setdiff(codebook_codes, "nothing")))  # every code has a row in Table S1

arm_counts <- function(v) sapply(arms, \(a) sum(v[coded$condition == a]))
header <- rbind(
  Participants = sapply(arms, \(a) sum(df$condition == a)),
  `Wrote anything` = arm_counts(rep(TRUE, nrow(coded))),
  `Wrote something beyond "no"` = arm_counts(coded$said))
body <- t(sapply(names(code_labels), \(k) arm_counts(coded[[k]])))
rownames(body) <- code_labels
table_s1 <- rbind(header, body)
table_s1 <- data.frame(Code = rownames(table_s1), table_s1, Total = rowSums(table_s1),
                       check.names = FALSE, row.names = NULL)
names(table_s1) <- c("", "Control", "T1", "T2", "T3", "T4", "Total")
table_s1[] <- lapply(table_s1, \(x) if (is.numeric(x)) fmt_n(x) else x)

# The control-group comment counted under "presentation" in Table S2 is a misread, as the prose says
control_pres_misread <- with(coded, sum(condition == "Control" & sat_presentation <= 2 & said & wrong_meal))
stopifnot(control_pres_misread == dp("Control", "presentation"))
# Comments asking for more options, fewest in any arm
more_options_min <- min(sapply(arms, \(a) code_total("more_options", a)))
# Outside T2: comments on the default, or feeling pushed toward tofu
n_default_or_pushed_outside_t2 <- noticed_outside_t2
