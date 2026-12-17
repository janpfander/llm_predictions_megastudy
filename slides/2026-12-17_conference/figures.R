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
                      limits = c(-0.25, 1), lab = "Correlation with the effects in the human data") {
  mean_col <- if (colour_by_kind) unname(kind_cols[as.character(refs$label)]) else col$cyan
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
    geom_point(data = refs, aes(x = mean), shape = 23, size = 7.5, fill = mean_col, colour = "white", stroke = 1.2) +
    gtext(data = refs, aes(x = mean, y = y - .47, label = paste("mean score", f2(mean))),
          colour = mean_col, size = 6, fontface = "bold", vjust = 1)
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

# A dot plot as an SVG in the page. Pointing at a dot shows the submission and its
# score. `d` is the data of the dots, in the same order as in the plot.
sub_label <- function(x) str_replace(x, "submission_(\\d+)_?([a-z]?)", "Submission \\1\\2")
html_dots <- function(p, d, w = 12, h = 4.9) {
  drawn <- keep(ggplot_build(p)$data, \(l) "shape" %in% names(l) && nrow(l) == nrow(d) && !any(l$shape == 23))[[1]]
  # ggbeeswarm may reorder the dots: find the submission of each drawn dot by row and value
  d$row <- match(d$label, rev(unique(as.character(d$label))))
  key_d <- make.unique(paste(d$row, sprintf("%.10f", d$x)))
  key_p <- make.unique(paste(round((drawn$y - 1) / 1.45) + 1, sprintf("%.10f", drawn$x)))
  stopifnot(setequal(key_d, key_p))
  tip <- paste0(sub_label(d$submission), ": ", f2(d$x))[match(key_p, key_d)]
  f <- svglite::svgstring(width = w, height = h, bg = "transparent", standalone = FALSE, fix_text_size = FALSE)
  print(p); dev.off()
  s <- f() |> str_remove_all(" clip-path='url\\([^)]*\\)'") |> str_replace_all("(?<!Space )Grotesk", "Space Grotesk") |>
    str_replace("<svg ", "<svg data-dots='1' ")
  parts <- str_split_1(s, "<circle ")
  stopifnot(length(parts) == nrow(d) + 1)
  s <- paste0(parts[1], paste0("<circle data-tip='", tip, "' ", parts[-1], collapse = ""))
  cat("```{=html}\n<div class='dots'>", s, "</div>\n```\n", sep = "")
}
html_dots_script <- function() cat("```{=html}\n<script>window.addEventListener('load',()=>document.querySelectorAll('.dots svg').forEach(s=>{const N='http://www.w3.org/2000/svg',g=document.createElementNS(N,'g'),r=document.createElementNS(N,'rect'),t=document.createElementNS(N,'text');g.setAttribute('class','tip');g.append(r,t);s.append(g);const W=s.viewBox.baseVal.width;s.querySelectorAll('circle').forEach(c=>{c.addEventListener('mouseenter',()=>{t.textContent=c.dataset.tip;g.style.display='block';const b=t.getBBox(),x=Math.min(Math.max(+c.getAttribute('cx')-b.width/2,12),W-b.width-12),y=+c.getAttribute('cy')-20;t.setAttribute('x',x);t.setAttribute('y',y);const q=t.getBBox();r.setAttribute('x',q.x-9);r.setAttribute('y',q.y-5);r.setAttribute('width',q.width+18);r.setAttribute('height',q.height+10)});c.addEventListener('mouseleave',()=>g.style.display='none')})}))</script>\n```\n")

# One submission: predicted effects against the effects in the human data, as an
# SVG. Pointing at a dot writes its intervention and outcome above the plot.
html_effects <- function(pairs, r, outcome_labels, w = 760, h = 540) {
  num <- function(x) sub("^-", "\u2212", sprintf("%.1f", x))
  esc <- function(x) gsub('"', "&quot;", gsub("<", "&lt;", gsub("&", "&amp;", x)))
  m <- list(l = 80, r = 15, t = 50, b = 75)
  px <- scales::rescale_pal(c(m$l, w - m$r)); py <- scales::rescale_pal(c(h - m$b, m$t))
  rx <- range(pairs$estimate_l, 0) + c(-.12, .12); ry <- range(pairs$estimate_h, 0) + c(-.4, .4)
  sx <- \(v) round(px((v - rx[1]) / diff(rx)), 1); sy <- \(v) round(py((v - ry[1]) / diff(ry)), 1)
  bx <- scales::breaks_extended(5)(pairs$estimate_l); bx <- bx[bx >= rx[1] & bx <= rx[2]]
  by <- scales::breaks_extended(5)(pairs$estimate_h); by <- by[by >= ry[1] & by <= ry[2]]
  dots <- pairs |> mutate(
    what = esc(paste0(condition, " \u00d7 ", outcome_labels[outcome])),
    how = paste0("predicted ", num(estimate_l), ", human data ", num(estimate_h)))
  cat("```{=html}\n", glue::glue('<svg class="effects" viewBox="0 0 {w} {h}" width="{w}" height="{h}" role="img" aria-label="Predicted effects against the effects in the human data, r = {f2(r)}">'),
    glue::glue('<line class="zero" x1="{m$l}" x2="{w - m$r}" y1="{sy(0)}" y2="{sy(0)}"/><line class="zero" x1="{sx(0)}" x2="{sx(0)}" y1="{m$t}" y2="{h - m$b}"/>'),
    glue::glue('<text class="tick" text-anchor="middle" x="{sx(bx)}" y="{h - m$b + 28}">{sub("^-", "\u2212", bx)}</text>'),
    glue::glue('<text class="tick" text-anchor="end" x="{m$l - 12}" y="{sy(by) + 7}">{sub("^-", "\u2212", by)}</text>'),
    glue::glue('<text class="axis" text-anchor="middle" x="{(m$l + w - m$r) / 2}" y="{h - 12}">Predicted effect (percentage points)</text>'),
    glue::glue('<text class="axis" text-anchor="middle" transform="translate(24 {(m$t + h - m$b) / 2}) rotate(-90)">Effect in the human data (percentage points)</text>'),
    glue::glue('<text class="r" x="{m$l + 15}" y="{m$t + 45}">r = {f2(r)}</text>'),
    glue::glue_data(dots, '<circle cx="{sx(estimate_l)}" cy="{sy(estimate_h)}" r="6.5" data-what="{what}" data-how="{how}"/>'),
    glue::glue('<text class="read" x="{m$l}" y="18"></text><text class="read how" x="{m$l}" y="42"></text></svg>'),
    "<script>document.querySelectorAll('svg.effects').forEach(s=>{const t=s.querySelectorAll('.read');s.querySelectorAll('circle').forEach(c=>{c.addEventListener('mouseenter',()=>{t[0].textContent=c.dataset.what;t[1].textContent=c.dataset.how});c.addEventListener('mouseleave',()=>{t[0].textContent=t[1].textContent=''})})})</script>",
    "```\n", sep = "\n")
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
    theme_slide + theme(axis.text = element_blank(), panel.grid.major.x = element_blank(),
                        panel.spacing = unit(3, "lines"), strip.text = element_text(size = rel(1.1)))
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
    theme(panel.grid.major.x = element_blank(), axis.text = element_blank(), panel.spacing = unit(5, "lines"), aspect.ratio = .85)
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

# Calibration slopes of submissions with and without calibration, 1 is ideal
plot_slopes <- function(d) {
  lev <- rev(unique(as.character(d$label)))
  d <- d |> mutate(y = 1 + 1.45 * (match(label, lev) - 1))
  ggplot(d, aes(x, y)) +
    geom_vline(xintercept = 1, colour = col$ink, linewidth = 1, linetype = "dashed") +
    geom_quasirandom(aes(colour = kind), orientation = "y", width = .3, size = 3.8, alpha = .85) +
    scale_colour_manual(values = kind_cols) +
    annotate("text", x = .98, y = 3.25, label = "effects too large", hjust = 1, colour = col$soft, size = 6, family = "Grotesk") +
    annotate("text", x = 1.02, y = 3.25, label = "effects too small", hjust = 0, colour = col$soft, size = 6, family = "Grotesk") +
    scale_y_continuous(breaks = 1 + 1.45 * (seq_along(lev) - 1), labels = lev, limits = c(.4, 3.4)) +
    scale_x_continuous(labels = \(x) sub("^-", "\u2212", sprintf("%.1f", x))) +
    labs(x = "Calibration slope (1 is ideal)", y = NULL) + theme_slide +
    theme(axis.text.y = element_text(face = "bold", size = rel(1), hjust = 0, lineheight = 1))
}
