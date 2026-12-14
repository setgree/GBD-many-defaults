#' Registered design constants. Change these only with a stated deviation.

arms <- c("Control", "T1", "T2", "T3", "T4")

alpha <- 0.01  # all significance tests

# H1: minimum uptake gain over Control (proportions), each arm judged on its own
h1_thresholds <- c(T1 = 0.10, T2 = 0.20, T3 = 0.30, T4 = 0.30)

# H2: dissatisfaction ceilings; point estimate AND 95% Wilson upper bound must be below
h2_ceilings <- c(T1 = 0.20, T2 = 0.30, T3 = 0.20, T4 = 0.20)

# Control has no registered ceiling; its rate is reported against this benchmark
control_dissatisfaction_benchmark <- 0.10

wilson_confidence <- 0.95
