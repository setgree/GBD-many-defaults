#' Code Free-Text Dietary Restrictions into Categories
#'
#' The registered exploratory coding of `diet_text` (pre-registration, "Exploratory:
#' Dietary Identity from Open Text"): case-insensitive regex, checked in order, so
#' "vegan" wins over "allergy" when both appear. Registered as provisional, to be
#' finalized after reading the real responses. Since the October 2026 instrument,
#' diet_text is filled only when Q10 = Yes, so blanks are "None stated."
#'
#' @param x A character vector of free-text responses.
#' @return A character vector of categories.
#'

classify_diet <- function(x) {
  x <- tolower(trimws(dplyr::coalesce(x, "")))
  dplyr::case_when(
    grepl("vegan", x)                            ~ "Vegan",
    grepl("vegetar|veggie", x)                   ~ "Vegetarian",
    grepl("pesc", x)                             ~ "Pescatarian",
    grepl("flexi", x)                            ~ "Flexitarian",
    grepl("omnivore|eat everything|eat meat", x) ~ "Omnivore (stated)",
    x %in% c("", "none", "no", "n/a", "no restrictions", "none that i know of")
                                                 ~ "None stated",
    grepl("allerg|intoleran|celiac|gluten|nut|dairy|shellfish|lactose", x)
                                                 ~ "Allergy/intolerance only",
    grepl("halal", x)                            ~ "Halal",
    grepl("kosher", x)                           ~ "Kosher",
    TRUE                                         ~ "Other/uncoded"
  )
}
