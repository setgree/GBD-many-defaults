#' Second-pass check: comments whose words suggest a code they did not get.
#' Run from the repo root after combine-codes.R. Writes audit-keywords.txt; every hit was read.

library(readr)
library(dplyr)

coded <- read_csv("./materials/free-text-coding/coded.csv", show_col_types = FALSE) |>
  filter(!trivial)

checks <- list(
  spicy          = "spic|jalape|jalen|sriracha|siracha|sirracha|sriacha|hot sauce|\\bhot\\b|pepper|mild",
  cilantro       = "cilantro|coriander|soap",
  cant_eat       = "gluten|allerg|celiac|\\bsoy\\b|intoleran|can.?t eat|cannot eat|unable to eat|restrict|diabet|kosher|halal|carb|keto|stomach",
  protein        = "protein",
  other_plant    = "bean|lentil|chickpea|hummus|beyond|impossible|incredible|gardein|seitan|tempeh|veggie burger|mushroom|\\begg",
  same_dish      = "same|similar|identical|differ",
  wants_info     = "picture|image|photo|allergen|label|detail|on the side|as a side|customi|remove|leave off|bullet",
  unfamiliar_food = "never (had|tried|eaten)|familiar|know what|recogni",
  free_meal      = "\\bfree\\b|\\bpay",
  checkbox       = "check ?box|uncheck|unclick|one option|only saw|trick|confus|instructions",
  wrong_meal     = "misread|misclick|accident|meant to|mistake|wrong|too late|intended",
  noticed_default = "default|pre-?select|preselect|already (selected|checked|chosen)|pre-?checked",
  felt_steered   = "guilt|pressur|push|manipul|nudg|steer|forc|slant|judg|wanted me|trying to (get|make)",
  message_any    = "sustainab|environment|green ?house|emission|eco\\b|eco-|eco |inclusi|planet|climate|carbon|virtue|politic|propaganda|lecture",
  tofu_any       = "tofu",
  meat_any       = "\\bmeat|beef|pork|fish|salmon|seafood|shrimp",
  veg_any        = "vegan|vegetarian|plant.?based|veggie",
  likes_food     = "delicious|yum|tasty|sounds (good|great|amazing)|hungry|love (banh|bahn)|salivat",
  survey         = "survey|study|research|participat|opportunit"
)

# For the *_any checks, list hits lacking every code in the family
families <- list(
  message_any = c("message_objection", "message_approval", "less_sustainable", "inclusion_objection", "felt_steered"),
  tofu_any    = c("tofu_negative", "tofu_positive", "prefers_meat", "tried_new", "glad_veg_option", "protein"),
  meat_any    = c("more_options", "prefers_meat", "glad_veg_option", "tofu_negative"),
  veg_any     = c("glad_veg_option", "tofu_negative", "prefers_meat", "other_plant", "message_approval")
)

out <- character()
for (k in names(checks)) {
  hit <- grepl(checks[[k]], coded$comment, ignore.case = TRUE, perl = TRUE)
  has <- if (k %in% names(families)) {
    Reduce(`|`, lapply(families[[k]], \(f) coded[[f]]))
  } else coded[[k]]
  miss <- coded[hit & !has, ]
  out <- c(out, sprintf("\n=== %s: %d keyword hits without the code ===", k, nrow(miss)),
           sprintf("%d|%s|%s|%d/%d/%d|%s| %s", miss$comment_id, miss$condition, miss$meal,
                   miss$sat_meal, miss$sat_choices, miss$sat_presentation, miss$codes, miss$comment))
}
writeLines(out, "./materials/free-text-coding/audit-keywords.txt")
cat("Wrote audit-keywords.txt:", length(out), "lines\n")
