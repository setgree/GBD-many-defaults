#' Figures 3 and 4 -> ./results/figures/fig-3.png, fig-4.png
#'
#' Figure 3: each default's effect on plant-based uptake against its effect on dissatisfaction
#' with how the choices were presented, both relative to control, with 99% confidence intervals.
#' Figure 4: dissatisfaction with the chosen meal and with how the choices were
#' presented, by arm, with 95% Wilson intervals.
#'
#' Run from the repo root: Rscript scripts-and-functions/results-figures.R

data_source <- "real"
suppressMessages({
  source("./scripts-and-functions/libraries.R")
  source("./scripts-and-functions/functions.R")
  source("./scripts-and-functions/registered-constants.R")
  source("./scripts-and-functions/load-survey-data.R")
})

observed_color  <- "#257de0"  # treatment arms
reference_color <- "#7a7a7a"  # control and predictions
text_color      <- "#191919"

arm_labels <- c(Control = "Control",
                T1 = "T1: Tofu pre-selected",
                T2 = "T2: Pre-checked box",
                T3 = "T3: Pre-selected +\ninclusivity message",
                T4 = "T4: Pre-selected +\nenvironmental message")

figure_theme <- theme_minimal(base_size = 11) +
  theme(panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_line(colour = "grey90", linewidth = 0.3),
        axis.text = element_text(colour = text_color),
        axis.title = element_text(colour = text_color),
        legend.position = "top",
        legend.justification = "left",
        legend.title = element_blank(),
        strip.text = element_text(face = "bold", hjust = 0, colour = text_color),
        panel.spacing.x = unit(1.2, "lines"),
        plot.background = element_rect(fill = "white", colour = NA))

# Figure 3 ---------------------------------------------------------------------------

effects_vs_control <- function(outcome) {
  df |> sum_lm_robust(!!rlang::sym(outcome), condition) |>
    filter(term != "(Intercept)") |>
    transmute(arm = sub("condition", "", term), estimate, ci_low, ci_high)
}

tradeoff <- inner_join(effects_vs_control("chose_veg"), effects_vs_control("dissat_presentation"),
                       by = "arm", suffix = c("_uptake", "_setup")) |>
  mutate(label = c(T1 = "T1: Pre-selected", T2 = "T2: Pre-checked box",
                   T3 = "T3: Inclusivity message", T4 = "T4: Environmental message")[arm],
         label_vjust = ifelse(arm == "T4", 1.8, -0.8))  # T4's label below, clear of T2's bar

tradeoff_plot <- ggplot(tradeoff, aes(x = 100 * estimate_setup, y = 100 * estimate_uptake)) +
  geom_hline(yintercept = 0, colour = "grey60", linewidth = 0.4) +
  geom_vline(xintercept = 0, colour = "grey60", linewidth = 0.4) +
  geom_errorbar(aes(ymin = 100 * ci_low_uptake, ymax = 100 * ci_high_uptake),
                width = 0, colour = observed_color, linewidth = 0.6, alpha = 0.6) +
  geom_errorbar(aes(xmin = 100 * ci_low_setup, xmax = 100 * ci_high_setup), orientation = "y",
                width = 0, colour = observed_color, linewidth = 0.6, alpha = 0.6) +
  geom_point(colour = observed_color, size = 3.2) +
  geom_text(aes(label = label, vjust = label_vjust), hjust = -0.08, size = 3.3, colour = text_color) +
  scale_x_continuous(limits = c(-2, 32), breaks = seq(0, 30, 10)) +
  scale_y_continuous(limits = c(-4, 34), breaks = seq(0, 30, 10)) +
  labs(x = "Increase in dissatisfaction with how the choices were presented (pp.)",
       y = "Increase in plant-based uptake (pp.)") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major = element_line(colour = "grey92", linewidth = 0.3),
        axis.text = element_text(colour = text_color),
        axis.title = element_text(colour = text_color),
        plot.background = element_rect(fill = "white", colour = NA))

# Figure 4 ---------------------------------------------------------------------------

dissatisfaction_rates <- bind_rows(
  df |> arm_proportions(dissat_chosen) |> mutate(item = "With the meal they chose"),
  df |> arm_proportions(dissat_presentation) |> mutate(item = "With how the choices were presented")) |>
  mutate(arm_label = factor(arm_labels[as.character(condition)], levels = arm_labels),  # Control at the bottom, T4 at the top
         is_control = condition == "Control",
         item = factor(item, levels = c("With the meal they chose",
                                        "With how the choices were presented")))

control_rates <- filter(dissatisfaction_rates, is_control)

dissatisfaction_plot <- ggplot(dissatisfaction_rates, aes(y = arm_label, x = 100 * proportion)) +
  geom_vline(data = control_rates, aes(xintercept = 100 * proportion),
             colour = reference_color, linetype = "dashed", linewidth = 0.4) +
  geom_errorbar(aes(xmin = 100 * ci_low, xmax = 100 * ci_high, colour = is_control), orientation = "y",
                 width = 0, linewidth = 0.8) +
  geom_point(aes(colour = is_control), size = 3.2) +
  geom_text(aes(label = sprintf("%.1f", 100 * proportion)), vjust = -1.1, size = 3.3, colour = text_color) +
  scale_colour_manual(values = c(`TRUE` = reference_color, `FALSE` = observed_color), guide = "none") +
  facet_wrap(~ item, ncol = 2) +
  scale_x_continuous(limits = c(0, 40), breaks = seq(0, 40, 10)) +
  labs(x = "Participants dissatisfied (%), with 95% confidence intervals", y = NULL) +
  figure_theme

dir.create("./results/figures", showWarnings = FALSE, recursive = TRUE)
ggsave("./results/figures/fig-3.png", tradeoff_plot, width = 6.5, height = 4.5, dpi = 300, bg = "white")
ggsave("./results/figures/fig-4.png", dissatisfaction_plot, width = 6.5, height = 3.8, dpi = 300, bg = "white")
