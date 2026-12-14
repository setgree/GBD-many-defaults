#' Figure 2: the meal-choice screen in each arm, typeset from the wording in
#' materials/survey-materials/final-instrument.qsf (checked 2026-12-03). Not a
#' screenshot: Qualtrics' layout is approximated. Run from the repo root:
#'   Rscript scripts-and-functions/arm-screens.R
#' Output: results/figures/fig-2.png

library(ggplot2)
library(patchwork)
library(stringr)

tofu_full    <- "Tofu Bánh Mì (baguette, marinated tofu, pickled daikon, carrots, cucumber, jalapeño, cilantro, sriracha sauce)"
chicken_full <- "Chicken Bánh Mì (baguette, grilled chicken, pickled daikon, carrots, cucumber, jalapeño, cilantro, sriracha sauce)"
ballot       <- "Lunch will be served at this event. Please select which of the two options you'd prefer:"
framed <- function(reason) paste0(
  "For lunch, we are offering a Tofu Bánh Mì (baguette, marinated tofu, pickled daikon, carrots, ",
  "cucumber, jalapeño, cilantro, sriracha sauce). ", reason, " If you would like a Chicken Bánh Mì ",
  "(baguette, grilled chicken, pickled daikon, carrots, cucumber, jalapeño, cilantro, sriracha sauce) ",
  "instead, please indicate below.")

arms <- list(
  list(label = "Control: no default",
       prompt = ballot,
       options = list(c("radio_off", tofu_full), c("radio_off", chicken_full))),
  list(label = "T1: Plant-based option pre-selected",
       prompt = ballot,
       options = list(c("radio_on", tofu_full), c("radio_off", chicken_full))),
  list(label = "T2: Pre-checked opt-out box",
       prompt = paste0("Lunch will be served at this event (Tofu Bánh Mì: baguette, marinated tofu, pickled ",
                       "daikon, carrots, cucumber, jalapeño, cilantro, sriracha sauce). Please uncheck the box ",
                       "below if you wish to have the Chicken Bánh Mì (baguette, grilled chicken, pickled daikon, ",
                       "carrots, cucumber, jalapeño, cilantro, sriracha sauce) instead."),
       options = list(c("box_on", tofu_full))),
  list(label = "T3: Pre-selected, with an inclusivity message",
       prompt = framed(paste("We have found this to be the most inclusive option that meets the most diners'",
                             "needs, including religious groups and people with allergies.")),
       options = list(c("radio_on", "Tofu Bánh Mì"), c("radio_off", "Chicken Bánh Mì"))),
  list(label = "T4: Pre-selected, with an environmental message",
       prompt = framed(paste("We have found this to be the most sustainable option, with significantly lower",
                             "greenhouse gas emissions than meat-based meals.")),
       options = list(c("radio_on", "Tofu Bánh Mì"), c("radio_off", "Chicken Bánh Mì"))))

wrap_width <- 100
line_h     <- 0.30   # vertical space per text line (plot units)

panel <- function(arm) {
  prompt_lines <- str_count(str_wrap(arm$prompt, wrap_width), "\n") + 1
  y <- 0
  y_prompt <- y; y <- y - prompt_lines * line_h - 0.25
  opts <- lapply(arm$options, function(o) {
    n_lines <- str_count(str_wrap(o[2], wrap_width - 8), "\n") + 1
    row <- data.frame(state = o[1], text = str_wrap(o[2], wrap_width - 8), y = y,
                      y_mid = y - n_lines * line_h / 2 + 0.03, h = n_lines * line_h + 0.12)
    y <<- y - n_lines * line_h - 0.25
    row
  })
  opts <- do.call(rbind, opts)
  bottom <- y

  p <- ggplot() +
    # the "screen"
    annotate("rect", xmin = -0.3, xmax = 10.3, ymin = bottom - 0.05, ymax = 0.35,
             fill = "white", colour = "grey55", linewidth = 0.4) +
    annotate("text", x = 0, y = y_prompt, label = str_wrap(arm$prompt, wrap_width),
             hjust = 0, vjust = 1, size = 3, lineheight = 1) +
    # highlight behind the selected option, as Qualtrics shows it
    geom_rect(data = subset(opts, state %in% c("radio_on", "box_on")),
              aes(xmin = 0.05, xmax = 9.6, ymin = y_mid - h / 2 - 0.02, ymax = y_mid + h / 2 + 0.02),
              fill = "#dbe9f6", colour = NA) +
    geom_text(data = opts, aes(x = 0.75, y = y, label = text),
              hjust = 0, vjust = 1, size = 3, lineheight = 1)

  radios <- subset(opts, state %in% c("radio_on", "radio_off"))
  if (nrow(radios)) p <- p +
    geom_point(data = radios, aes(x = 0.35, y = y_mid), shape = 21, size = 3.6, fill = "white", colour = "grey20")
  on <- subset(opts, state == "radio_on")
  if (nrow(on)) p <- p + geom_point(data = on, aes(x = 0.35, y = y_mid), shape = 16, size = 1.9, colour = "grey10")
  boxes <- subset(opts, state == "box_on")
  if (nrow(boxes)) p <- p +
    geom_point(data = boxes, aes(x = 0.35, y = y_mid), shape = 22, size = 3.8, fill = "grey10", colour = "grey10") +
    geom_text(data = boxes, aes(x = 0.35, y = y_mid), label = "✓", colour = "white", size = 2.8, fontface = "bold")

  p + coord_cartesian(xlim = c(-0.35, 10.35), ylim = c(bottom - 0.1, 0.4), expand = FALSE) +
    labs(title = arm$label) +
    theme_void() +
    theme(plot.title = element_text(size = 9.5, face = "bold", margin = margin(b = 3)),
          plot.margin = margin(4, 2, 6, 2))
}

panels  <- lapply(arms, panel)
heights <- sapply(arms, function(a) {
  n <- str_count(str_wrap(a$prompt, wrap_width), "\n") + 1 +
    sum(sapply(a$options, function(o) str_count(str_wrap(o[2], wrap_width - 8), "\n") + 1))
  n * line_h + 0.25 * (length(a$options) + 1) + 0.6
})

fig <- wrap_plots(panels, ncol = 1, heights = heights)
dir.create("./results/figures", showWarnings = FALSE, recursive = TRUE)
ragg::agg_png("./results/figures/fig-2.png", width = 6.5, height = 8.6, units = "in", res = 300)
print(fig)
invisible(dev.off())
