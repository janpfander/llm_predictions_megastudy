# Figures of the slides, drawn for a dark background. Data: slide_data.rds.
library(tidyverse)
library(ggbeeswarm)
systemfonts::register_font(
  "Grotesk", plain = "fonts/SpaceGrotesk-Regular.ttf", bold = "fonts/SpaceGrotesk-Bold.ttf")

col <- list(bg = "#160F2E", panel = "#1E1547", ink = "#ECE4FF", soft = "#B9AEDD", rule = "#3A2B6B",
            magenta = "#FF4D9D", cyan = "#36E1FF", yellow = "#FFD23F", green = "#6EF7A0", orange = "#FF7849")
kind_cols <- c(Personas = col$yellow, Forecasts = col$cyan)
f2 <- function(x) sub("^-", "\u2212", sprintf("%.2f", x))

theme_slide <- theme_minimal(base_size = 20, base_family = "Grotesk") +
  theme(text = element_text(colour = col$ink),
        axis.text = element_text(colour = col$ink, size = rel(0.85)),
        axis.title = element_text(colour = col$soft, size = rel(0.85)),
        strip.text = element_text(colour = col$ink, face = "bold", size = rel(0.95), hjust = 0),
        panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(),
        panel.grid.major.x = element_line(colour = col$rule, linewidth = 0.4),
        plot.background = element_rect(fill = col$bg, colour = NA),
        panel.background = element_rect(fill = col$bg, colour = NA),
        legend.position = "none", plot.margin = margin(5, 15, 5, 5))
gtext <- function(...) geom_text(..., family = "Grotesk")

# One row of dots per group, with the mean and the ceiling.
# d: label, x, kind. refs: label, mean, ceiling, lo, hi
plot_dots <- function(d, refs, colour_by_kind = FALSE, show_ceiling = TRUE, crowd = NULL,
                      limits = c(-0.25, 1), lab = "Correlation with the observed effects") {
  lev <- rev(unique(as.character(refs$label)))
  at   <- 1 + 1.45 * (seq_along(lev) - 1)   # room between the rows for the labels
  d    <- d    |> mutate(y = at[match(label, lev)])
  refs <- refs |> mutate(y = at[match(label, lev)])
  p <- ggplot(d, aes(x, y))
  if (show_ceiling) p <- p +
    geom_rect(data = refs, aes(xmin = lo, xmax = hi, ymin = y - .4, ymax = y + .4), inherit.aes = FALSE,
              fill = col$magenta, alpha = 0.16) +
    geom_segment(data = refs, aes(x = ceiling, xend = ceiling, y = y - .4, yend = y + .4),
                 colour = col$magenta, linewidth = 1.6) +
    gtext(data = refs, aes(x = ceiling, y = y + .47, label = paste("ceiling", f2(ceiling))),
          colour = col$magenta, size = 6, fontface = "bold", vjust = 0)
  p <- p +
    (if (colour_by_kind)
      geom_quasirandom(aes(colour = kind), orientation = "y", width = 0.22, size = 3.4, alpha = 0.85)
     else geom_quasirandom(colour = col$soft, orientation = "y", width = 0.22, size = 3.4, alpha = 0.8)) +
    scale_colour_manual(values = kind_cols) +
    geom_point(data = refs, aes(x = mean), shape = 23, size = 7, fill = "white", colour = col$bg, stroke = 1.2) +
    gtext(data = refs, aes(x = mean, y = y - .47, label = paste("mean score", f2(mean))),
          colour = "white", size = 6, fontface = "bold", vjust = 1)
  if (!is.null(crowd)) p <- p +
    annotate("segment", x = crowd, xend = crowd, y = .6, yend = 1.4, colour = col$green, linewidth = 1.6) +
    annotate("text", x = crowd + .012, y = 1.47, label = paste("averaged prediction", f2(crowd)), colour = col$green,
             size = 6, fontface = "bold", vjust = 0, hjust = 1, family = "Grotesk")
  p + scale_x_continuous(limits = limits, breaks = seq(-.2, 1, .2), labels = \(x) sub("^-", "\u2212", sprintf("%.1f", x))) +
    scale_y_continuous(breaks = at, labels = lev, limits = c(.3, max(at) + .7)) +
    labs(x = lab, y = NULL) + theme_slide +
    theme(axis.text.y = element_text(face = "bold", size = rel(1), hjust = 0, lineheight = 1))
}

ref_row <- function(label, mean, ceil) tibble(label, mean, ceiling = ceil$ceiling, lo = ceil$ceiling_lo, hi = ceil$ceiling_hi)

# One submission: predicted against observed effects
plot_effects <- function(pairs, r) {
  ggplot(pairs, aes(estimate_l, estimate_h)) +
    geom_hline(yintercept = 0, colour = col$rule) + geom_vline(xintercept = 0, colour = col$rule) +
    geom_point(colour = col$cyan, alpha = 0.75, size = 3.2) +
    annotate("text", x = -Inf, y = Inf, label = paste("r =", f2(r)), hjust = -0.2, vjust = 1.6,
             colour = "white", size = 9, fontface = "bold", family = "Grotesk") +
    scale_y_continuous(labels = \(x) sub("^-", "\u2212", x)) + scale_x_continuous(labels = \(x) sub("^-", "\u2212", x)) +
    labs(x = "Predicted effect (percentage points)", y = "Observed effect (percentage points)") +
    theme_slide + theme(panel.grid.major = element_blank())
}

# The two questions inside the grid of 16 x 13 effects
plot_grids <- function() {
  g <- expand_grid(panel = c("Which outcomes change?", "Which interventions work best?"),
                   intervention = 1:16, outcome = 1:13) |>
    mutate(panel = fct_inorder(panel),
           on = if_else(panel == "Which outcomes change?", intervention == 6, outcome == 4))
  ggplot(g, aes(outcome, -intervention)) +
    geom_tile(aes(fill = case_when(!on ~ "off", panel == "Which outcomes change?" ~ "a", .default = "b")),
              width = .86, height = .82) +
    scale_fill_manual(values = c(off = "#2B2058", a = col$ink, b = col$ink)) +
    facet_wrap(~panel) + labs(x = "13 outcomes", y = "16 interventions") +
    theme_slide + theme(axis.text = element_blank(), panel.grid.major = element_blank(),
                        panel.spacing = unit(3, "lines"), strip.text = element_text(size = rel(1.1)))
}

# Mean size of the effects
plot_size <- function(n) {
  tibble(what = fct_inorder(c("Observed", "Predicted")), v = c(n$abs_human, n$abs_pred)) |>
    ggplot(aes(v, fct_rev(what), fill = what)) + geom_col(width = .6) +
    gtext(aes(label = f2(v)), hjust = -.2, colour = "white", size = 9, fontface = "bold") +
    scale_fill_manual(values = c(Observed = col$soft, Predicted = col$orange)) +
    scale_x_continuous(limits = c(0, 3.1), expand = c(0, 0)) +
    labs(x = "Mean absolute effect (percentage points)", y = NULL) + theme_slide +
    theme(panel.grid.major = element_blank(), axis.text.x = element_blank(), axis.text.y = element_text(size = rel(1.2), face = "bold"))
}

plot_ceiling_demo <- function(d) {
  lim <- max(abs(c(d$true, d$observed)))
  long <- bind_rows(transmute(d, x = true, y = true, p = "Without sampling noise: r = 1"),
                    transmute(d, x = true, y = observed, p = paste("With sampling noise: r =", f2(cor(d$true, d$observed))))) |>
    mutate(p = fct_inorder(p))
  ggplot(long, aes(x, y)) + geom_abline(colour = col$rule, linewidth = 1) +
    geom_point(colour = col$magenta, alpha = .7, size = 2.8) + facet_wrap(~p) +
    coord_cartesian(xlim = c(-lim, lim), ylim = c(-lim, lim)) +
    labs(x = "True effect, which is also the perfect prediction", y = "Observed effect") + theme_slide +
    theme(panel.grid.major = element_blank(), axis.text = element_blank(), panel.spacing = unit(5, "lines"), aspect.ratio = .85)
}

plot_share <- function(n) {
  tibble(part = fct_inorder(c("True differences between effects", "Sampling noise")),
         v = c(n$var_obs - n$var_noise, n$var_noise)) |>
    mutate(share = v / sum(v), mid = cumsum(share) - share / 2) |>
    ggplot(aes(share, 1, fill = fct_rev(part))) + geom_col(width = .7, orientation = "y") +
    gtext(aes(x = mid, label = paste0(part, "\n", round(100 * share), "%")), colour = col$bg, size = 7,
          fontface = "bold", lineheight = 1) +
    scale_fill_manual(values = c("True differences between effects" = col$green, "Sampling noise" = col$soft)) +
    theme_void() + theme(legend.position = "none", plot.background = element_rect(fill = col$bg, colour = NA))
}

# Ceiling and mean score of every outcome
plot_outcomes <- function(d) {
  d |> mutate(label = fct_reorder2(label, mean_r, ceiling, .fun = \(a, b) 10 * last(b) + last(a), .desc = FALSE)) |>
    ggplot(aes(y = label)) +
    geom_segment(aes(x = ceiling_lo, xend = ceiling_hi), colour = col$magenta, alpha = .3, linewidth = 6) +
    geom_point(aes(x = ceiling), shape = "|", size = 8, colour = col$magenta) +
    geom_point(aes(x = mean_r), shape = 23, size = 5, fill = "white", colour = col$bg) +
    scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, .2)) +
    labs(x = "Correlation across the 16 interventions", y = NULL) + theme_slide
}

plot_spread <- function(d) {
  ggplot(d, aes(vr, kind, colour = kind)) +
    geom_vline(xintercept = 1, colour = col$ink, linewidth = 1, linetype = "dashed") +
    geom_quasirandom(orientation = "y", width = .25, size = 4, alpha = .85) +
    stat_summary(fun = mean, geom = "point", orientation = "y", shape = 23, size = 7, fill = "white", colour = col$bg) +
    scale_colour_manual(values = kind_cols) +
    labs(x = "Variance of simulated answers divided by variance of human answers", y = NULL) + theme_slide +
    theme(axis.text.y = element_text(face = "bold", size = rel(1.1)))
}

plot_ranking <- function(scores, ceil) {
  scores |> mutate(submission = fct_reorder(str_remove(submission, "submission_") |> str_replace("_", ""), pearson_r, .desc = TRUE)) |>
    ggplot(aes(submission, pearson_r, colour = kind)) +
    annotate("rect", xmin = -Inf, xmax = Inf, ymin = ceil$ceiling_lo, ymax = ceil$ceiling_hi, fill = col$magenta, alpha = .14) +
    geom_hline(yintercept = ceil$ceiling, colour = col$magenta, linewidth = 1.2) +
    geom_point(size = 3.4) + scale_colour_manual(values = kind_cols) +
    labs(x = "Submissions, from the highest to the lowest score", y = "Correlation") + theme_slide +
    theme(axis.text.x = element_blank(),
          panel.grid.major.x = element_blank(), panel.grid.major.y = element_line(colour = col$rule, linewidth = .4))
}
