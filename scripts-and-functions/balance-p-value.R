#' Joint Balance Test of One Covariate Across Arms
#'
#' Regresses the covariate on `condition` (HC2 standard errors) and returns the p value
#' of the joint test that every arm coefficient is zero, i.e. that the covariate's mean
#' is the same in all five arms. One p value per covariate, as in the Lin, Green &
#' Coppock SOP. Under random assignment this checks the randomization, not bias.
#'
#' @param dataset The analysis data frame; must contain `condition`.
#' @param variable The covariate's name, as a string (e.g. "age").
#' @return The joint-test p value.
#'

balance_p_value <- function(dataset, variable) {
  model <- estimatr::lm_robust(reformulate("condition", variable), data = dataset,
                               se_type = "HC2")
  f <- model$fstatistic
  unname(pf(f[1], f[2], f[3], lower.tail = FALSE))
}
