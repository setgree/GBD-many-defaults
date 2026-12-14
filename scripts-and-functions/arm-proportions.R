#' Proportion of a 0/1 Outcome by Arm, with Wilson Confidence Intervals
#'
#' One row per condition: how many respondents, how many scored 1, the proportion,
#' and its Wilson interval (via wilson_ci() in functions.R). This is the building
#' block for H2 (dissatisfaction vs. ceilings) and for any by-arm rate table, e.g.
#' `df |> arm_proportions(dissat_chosen)` or `df |> arm_proportions(chose_veg)`.
#'
#' @param dataset The analysis data frame; must contain `condition`.
#' @param outcome A 0/1 variable, unquoted.
#' @param conf Confidence level for the Wilson interval (default: 0.95, as registered for H2).
#' @return A data frame: condition, n, count, proportion, ci_low, ci_high.
#'

arm_proportions <- function(dataset, outcome, conf = 0.95) {
  outcome <- dplyr::enexpr(outcome)

  dataset |>
    dplyr::group_by(condition) |>
    dplyr::summarise(n = dplyr::n(), count = sum(!!outcome), .groups = "drop") |>
    dplyr::mutate(interval   = Map(wilson_ci, count, n, conf),
                  proportion = sapply(interval, `[[`, "est"),
                  ci_low     = sapply(interval, `[[`, "lo"),
                  ci_high    = sapply(interval, `[[`, "hi")) |>
    dplyr::select(condition, n, count, proportion, ci_low, ci_high)
}
