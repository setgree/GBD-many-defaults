#' Participant flow diagram (Figure 1) -> ./results/figures/fig-1.png
#'
#' Counts come from the data: df_raw (everyone randomized) from load-survey-data.R,
#' and data/GBD_defaults_not_randomized.csv for respondents who left before random
#' assignment or declined consent (they gave no study data, so they are not in the
#' survey file). Analyzed = finished and consented, per the PAP; attention-check
#' passers are the robustness sample.
#'
#' Run from the repo root: Rscript scripts-and-functions/flow-diagram.R

library(dplyr, warn.conflicts = F)
library(ggplot2)
library(readr)

data_source <- "real"
source("./scripts-and-functions/load-survey-data.R")

not_randomized <- read_csv("./data/GBD_defaults_not_randomized.csv", show_col_types = FALSE)

fmt_n <- function(x) format(x, big.mark = ",")

n_not_randomized <- sum(not_randomized$n)
n_randomized     <- nrow(df_raw)
n_began          <- n_randomized + n_not_randomized

arm_labels <- c(Control = "Control",
                T1 = "T1: Tofu\npre-selected",
                T2 = "T2: Pre-checked\nbox",
                T3 = "T3: Pre-selected +\ninclusivity message",
                T4 = "T4: Pre-selected +\nsustainability message")

arm_counts <- df_raw |>
  group_by(condition) |>
  summarise(randomized   = n(),
            not_finished = sum(!finished),
            analyzed     = sum(finished & consent %in% 1L),
            attentive    = sum(finished & consent %in% 1L & attn_pass %in% 1L),
            .groups = "drop") |>
  mutate(x = seq(1, 9, by = 2),
         arm_text      = paste0(arm_labels[as.character(condition)], "\nn = ", fmt_n(randomized)),
         lost_text     = paste0("Did not finish\nn = ", not_finished),
         analyzed_text = paste0("Analyzed\nn = ", fmt_n(analyzed),
                                "\n\nPassed attention\ncheck: n = ", fmt_n(attentive)))

box_width <- 1.75

# rectangles: one row per box
boxes <- bind_rows(
  tibble(x = 5, y = 9.6, w = 3.2, h = 0.8,
         label = paste0("Began the survey\nn = ", fmt_n(n_began))),
  tibble(x = 8.4, y = 8.5, w = 3.0, h = 1.0,
         label = paste0("Not randomized: n = ", n_not_randomized, "\n",
                        paste0(not_randomized$reason, ": n = ", not_randomized$n, collapse = "\n"))),
  tibble(x = 5, y = 7.4, w = 3.2, h = 0.8,
         label = paste0("Randomized\nn = ", fmt_n(n_randomized))),
  tibble(x = arm_counts$x, y = 5.6, w = box_width, h = 1.1, label = arm_counts$arm_text),
  # non-finishers branch off to the side of the arm -> analyzed arrow
  tibble(x = arm_counts$x + 0.37, y = 3.9, w = 1.0, h = 0.7, label = arm_counts$lost_text),
  tibble(x = arm_counts$x, y = 2.1, w = box_width, h = 1.4, label = arm_counts$analyzed_text))

arrow_style <- arrow(length = unit(0.08, "inches"), type = "closed")

flow_plot <- ggplot() +
  # began -> randomized, with a branch to the not-randomized box
  annotate("segment", x = 5, xend = 5, y = 9.2, yend = 7.8, arrow = arrow_style) +
  annotate("segment", x = 5, xend = 8.4 - 1.5, y = 8.5, yend = 8.5, arrow = arrow_style) +
  # randomized -> each arm
  annotate("segment", x = 5, xend = 5, y = 7.0, yend = 6.6) +
  annotate("segment", x = 1, xend = 9, y = 6.6, yend = 6.6) +
  annotate("segment", x = arm_counts$x, xend = arm_counts$x, y = 6.6, yend = 6.15,
           arrow = arrow_style) +
  # arm -> analyzed, with a branch to the did-not-finish box
  annotate("segment", x = arm_counts$x - 0.55, xend = arm_counts$x - 0.55, y = 5.05, yend = 2.8,
           arrow = arrow_style) +
  annotate("segment", x = arm_counts$x - 0.55, xend = arm_counts$x - 0.13, y = 3.9, yend = 3.9,
           arrow = arrow_style) +
  geom_rect(data = boxes, aes(xmin = x - w / 2, xmax = x + w / 2, ymin = y - h / 2, ymax = y + h / 2),
            fill = "white", colour = "black", linewidth = 0.4) +
  geom_text(data = boxes, aes(x = x, y = y, label = label), size = 3, lineheight = 0.95) +
  coord_cartesian(xlim = c(0, 10), ylim = c(1.3, 10.1), expand = FALSE) +
  theme_void() +
  theme(plot.background = element_rect(fill = "white", colour = NA))

dir.create("./results/figures", showWarnings = FALSE, recursive = TRUE)
ggsave("./results/figures/fig-1.png", flow_plot, width = 10, height = 7, dpi = 300, bg = "white")
