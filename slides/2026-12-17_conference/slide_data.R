# Every number and every figure of the slides is computed here from the stored
# results of analysis/benchmark_pipeline.R and analysis/participant_bootstrap.R.
# Run before rendering: Rscript slides/2026-12-17_conference/slide_data.R
# The results are not part of this repository. BENCHMARK_DIR names the folder
# that holds them.
# The checks at the end stop the script if a number differs from the manuscript
# draft of 2026-12-16.

library(tidyverse)

root    <- Sys.getenv("BENCHMARK_DIR", here::here("../llm_predictions_megastudy"))
res_dir <- file.path(root, "analysis/benchmark/results")
res     <- function(x) readRDS(file.path(res_dir, paste0(x, ".rds")))

pboot       <- res("participant_boot")
pairs_list  <- res("pairs_list")
registry    <- res("registry")
meta        <- res("submission_meta")
leaderboard <- res("leaderboard")
floor_labels <- res("floor_labels")
dist_list   <- res("dist_per_outcome_list")
sig         <- res("human_significance")
by_outcome  <- res("field_by_outcome")
mod_human   <- res("human_mod_side")
sub_pairs   <- res("subgroup_pairs_list")
prereg_ld   <- readRDS(file.path(res_dir, "prereg_split/leaderboard.rds"))
coding <- read_csv(file.path(root, "data/approaches/coding/codes.csv"), show_col_types = FALSE)

subs <- registry$submission
pairs_list <- pairs_list[subs]

wide_scores <- pboot$submission_ci |>
  filter(metric %in% c("pearson_r", "r_outcomes", "r_interventions", "r_primary")) |>
  select(submission, metric, value) |>
  pivot_wider(names_from = metric, values_from = value)

scores <- registry |>
  select(submission, submission_id, team_id, tier) |>
  left_join(wide_scores, by = "submission") |>
  left_join(leaderboard |> select(submission, rmse, beta), by = "submission") |>
  left_join(coding |> select(submission_id, pipeline_kind, persona_content, main_model_eci,
                             size_adjustment = effect_size_adjustment,
                             q6a_model_multiplicity,
                             es_small_verbal:int_numbers), by = "submission_id") |>
  left_join(meta |> select(submission, exposed_any), by = "submission") |>
  mutate(kind = if_else(pipeline_kind == "persona", "Personas", "Forecasts"),
         capable = !is.na(main_model_eci) &
           main_model_eci >= median(main_model_eci, na.rm = TRUE),
         # effect information: any of its 11 coded elements is "yes"
         informed = if_any(es_small_verbal:int_numbers, ~ .x == "yes"),
         informed = coalesce(informed, FALSE),
         abs_pred = map_dbl(pairs_list[submission], ~ mean(abs(.x$estimate_l))))

# Intervals and ceilings ------------------------------------------------------

boot_ci <- function(s, m) {
  pboot$draws |> filter(submission %in% s) |>
    summarise(v = mean(.data[[m]], na.rm = TRUE), .by = redraw) |>
    pull(v) |> quantile(c(.025, .975)) |> unname()
}
ceil <- bind_rows(
  pboot$ceilings |> select(scope, signal_share, ceiling, ceiling_lo, ceiling_hi),
  pboot$ceilings_within |> select(scope, signal_share, ceiling, ceiling_lo, ceiling_hi))
ceil_of <- function(pattern) ceil |> filter(str_detect(scope, pattern)) |> slice(1) |> as.list()

human <- pairs_list[[1]] |> select(condition, outcome, estimate_h, se_h)
rmse_zero <- sqrt(mean(human$estimate_h^2))

crowd <- pboot$submission_ci |> filter(submission == "Wisdom of crowds", metric == "pearson_r")

# Forecasts and personas ------------------------------------------------------

by_kind <- scores |>
  summarise(n = n(), teams = n_distinct(team_id), r = mean(pearson_r),
            r_outcomes = mean(r_outcomes), r_interventions = mean(r_interventions), r_trust = mean(r_primary),
            abs_pred = mean(abs_pred), beta = mean(beta, na.rm = TRUE),
            informed = sum(informed), capable = sum(capable),
            better_than_zero = sum(rmse < rmse_zero), .by = kind) |>
  split(~kind)
both <- scores |> filter(n_distinct(kind) == 2, .by = team_id) |>
  summarise(r = mean(pearson_r), .by = c(team_id, kind))
content <- scores |> filter(kind == "Personas") |>
  summarise(n = n(), r = mean(pearson_r), .by = persona_content)
models <- scores |> summarise(n = n(), r = mean(pearson_r), .by = c(kind, q6a_model_multiplicity))

size_codes <- c("fitted_external", "team_constant", "level_from_literature")
calibrated   <- scores |> filter(size_adjustment %in% size_codes)
uncalibrated <- scores |> filter(size_adjustment == "none")

# Answer distributions (Tier 1) and demographic groups ------------------------

spread <- dist_list |> imap_dfr(~ mutate(.x, submission = .y)) |>
  filter(submission %in% subs) |>
  summarise(vr = mean(variance_ratio, na.rm = TRUE), .by = submission) |>
  left_join(scores |> select(submission, kind), by = "submission")

subgroup_r <- sub_pairs[intersect(names(sub_pairs), subs)] |>
  imap_dfr(\(x, s) tibble(submission = s,
                          r = suppressWarnings(cor(x$estimate_l, x$estimate_h, use = "complete.obs"))))
mod_tests <- mod_human |>
  mutate(p = 2 * pnorm(-abs(estimate_h / se_h))) |> filter(!is.na(p)) |>
  mutate(p_bh = p.adjust(p, "BH"), .by = c(outcome, moderator))

# By outcome ------------------------------------------------------------------

outcome_labels <- c(
  trust_multidimensional = "Trust in climate scientists", belief_post = "Climate belief",
  policy_role_mean = "Policy role", trust_post = "Single-item trust",
  donation_ams = "Donation", inst_trust_mean = "Institutional trust",
  funding_perceptions = "Funding perceptions", concern_mean = "Climate concern",
  policy_specific_mean = "Specific climate policy", distrust_post = "Distrust",
  policy_general = "General climate policy", behavior_mean = "Pro-climate behavior",
  newsletter_signup = "Newsletter signup")
outcome_r <- imap_dfr(pairs_list, \(x, s) x |>
  summarise(r = suppressWarnings(cor(estimate_l, estimate_h)), .by = outcome) |>
  mutate(submission = s))
outcome_tbl <- pboot$ceilings |> filter(scope %in% names(outcome_labels)) |>
  left_join(outcome_r |> summarise(mean_r = mean(r, na.rm = TRUE), .by = outcome),
            by = c("scope" = "outcome")) |>
  mutate(label = outcome_labels[scope])

# By intervention -------------------------------------------------------------

intervention_tbl <- pboot$ceilings_intervention |>
  left_join(imap_dfr(pairs_list, \(x, s) x |>
              summarise(r = suppressWarnings(cor(estimate_l, estimate_h)), .by = condition)) |>
              summarise(mean_r = mean(r, na.rm = TRUE), .by = condition),
            by = c("condition" = "condition")) |>
  filter(!is.na(mean_r)) |> mutate(label = condition)
stopifnot(nrow(intervention_tbl) == 16)

# Distrust reverse-scored (not in the manuscript draft of 2026-12-16) ---------
# Distrust is the only outcome on which an intervention that works has a
# negative effect. Reversing it on both sides removes the credit for knowing that.

center <- function(x, g) x - ave(x, g)
two_scores <- function(d) tibble(
  outcomes      = cor(center(d$estimate_l, d$condition), center(d$estimate_h, d$condition)),
  interventions = cor(center(d$estimate_l, d$outcome), center(d$estimate_h, d$outcome)))
reverse <- function(d) d |>
  mutate(across(c(estimate_l, estimate_h), \(x) if_else(outcome == "distrust_post", -x, x)))
grid_h    <- pboot$grid |> left_join(human, by = c("condition", "outcome"))
noise_cov <- cov(pboot$redraws)
ceiling_reversed <- function(g) {
  sgn <- if_else(grid_h$outcome == "distrust_post", -1, 1)
  same <- outer(g, g, "==")
  m <- diag(nrow(grid_h)) - same / rowSums(same)
  sqrt(1 - sum(diag(m %*% (noise_cov * outer(sgn, sgn)))) / sum((m %*% (grid_h$estimate_h * sgn))^2))
}
reversed <- map_dfr(pairs_list, \(p) two_scores(reverse(p)))
sign_rule <- human |> mutate(estimate_l = if_else(outcome == "distrust_post", -1, 1))
distrust <- list(
  r_out = mean(reversed$outcomes), r_int = mean(reversed$interventions),
  ceil_out = ceiling_reversed(grid_h$condition), ceil_int = ceiling_reversed(grid_h$outcome),
  rule_out = cor(center(sign_rule$estimate_l, sign_rule$condition), center(sign_rule$estimate_h, sign_rule$condition)))
print(unlist(distrust))

# Split halves ----------------------------------------------------------------

split_share <- pboot$ceilings$signal_share_split_half[pboot$ceilings$scope == "All effects"]

# Numbers on the slides -------------------------------------------------------

gap <- pboot$gap_ci |> filter(submission %in% subs)
n <- list(
  teams = n_distinct(scores$team_id), subs = nrow(scores),
  participants = pboot$n_participants, effects = nrow(human),
  interventions = n_distinct(human$condition), outcomes = n_distinct(human$outcome),
  tiers = as.integer(table(scores$tier)),
  r_mean = mean(scores$pearson_r), r_mean_ci = boot_ci(subs, "pearson_r"),
  r_min = min(scores$pearson_r), r_max = max(scores$pearson_r),
  crowd = crowd$value, crowd_ci = c(crowd$lo, crowd$hi),
  above_crowd = sum(scores$pearson_r >= crowd$value),
  ceil_all = ceil_of("All effects"), ceil_out = ceil_of("across outcomes"),
  ceil_int = ceil_of("across interventions"), ceil_trust = ceil_of("trust_multidimensional"),
  r_out = mean(scores$r_outcomes), r_out_ci = boot_ci(subs, "r_outcomes"),
  r_int = mean(scores$r_interventions), r_int_ci = boot_ci(subs, "r_interventions"),
  r_trust = mean(scores$r_primary), r_trust_ci = boot_ci(subs, "r_primary"),
  below_ceiling = sum(gap$lo > 0),
  abs_pred = mean(scores$abs_pred), abs_human = mean(abs(human$estimate_h)),
  larger = mean(scores$abs_pred > mean(abs(human$estimate_h))),
  double = mean(scores$abs_pred >= 2 * mean(abs(human$estimate_h))),
  rmse = mean(scores$rmse), rmse_zero = rmse_zero, worse_than_zero = sum(scores$rmse > rmse_zero),
  beta = mean(scores$beta, na.rm = TRUE), beta_below1 = sum(scores$beta < 1, na.rm = TRUE),
  n_sig = sum(sig$counts$n_sig_bh[sig$counts$sample == "full"]),
  kind = by_kind, both_n = n_distinct(both$team_id),
  both = both |> summarise(r = mean(r), .by = kind) |> deframe(),
  content = content, models = models,
  calib_n = nrow(calibrated), calib_teams = n_distinct(calibrated$team_id),
  calib_small = sum(calibrated$beta > 1), calib_large = sum(calibrated$beta < 1),
  calib_miss = mean(abs(calibrated$beta - 1)), uncalib_miss = mean(abs(uncalibrated$beta - 1)),
  vr_kind = spread |> summarise(n = n(), vr = mean(vr), .by = kind),
  vr_below1 = sum(spread$vr < 1), vr_n = nrow(spread),
  sub_r = mean(subgroup_r$r, na.rm = TRUE), sub_max = max(subgroup_r$r, na.rm = TRUE),
  sub_n = sum(!is.na(subgroup_r$r)), sub_tested = nrow(mod_tests), sub_sig = sum(mod_tests$p_bh < .05),
  exposed_n = sum(scores$exposed_any), r_unexposed = mean(scores$pearson_r[!scores$exposed_any]),
  kind_unexposed = scores |> filter(!exposed_any) |>
    summarise(r = mean(pearson_r), .by = kind) |> deframe(),
  rank_rho = scores |> left_join(prereg_ld |> select(submission, r_half = pearson_r), by = "submission") |>
    summarise(rho = cor(pearson_r, r_half, method = "spearman"), m = mean(r_half)) |> as.list(),
  var_obs = pboot$observed_variance,
  var_noise = pboot$observed_variance * (1 - ceil_of("All effects")$signal_share),
  distrust = distrust, split_share = split_share, split_r = split_share / (2 - split_share))

# Checks against the manuscript draft of 2026-12-16 ---------------------------

check <- function(value, text) {
  digits <- if (str_detect(text, "\\.")) nchar(str_extract(text, "(?<=\\.).*")) else 0
  got <- sprintf(paste0("%.", digits, "f"), value)
  if (got != text) message("DIFFERS: ", deparse(substitute(value)), " = ", got, ", manuscript ", text)
  got == text
}
cont <- function(x, col) content[[col]][content$persona_content == x]
mod  <- function(k, m) models$r[models$kind == k & models$q6a_model_multiplicity == m]
ok <- c(
  check(n$teams, "26"), check(n$subs, "66"), check(n$participants, "21602"), check(n$effects, "208"),
  check(n$r_mean, "0.45"), check(n$r_mean_ci[1], "0.22"), check(n$r_mean_ci[2], "0.59"),
  check(n$r_min, "0.01"), check(n$r_max, "0.67"), check(n$crowd, "0.60"), check(n$above_crowd, "11"),
  check(n$crowd_ci[1], "0.30"), check(n$crowd_ci[2], "0.77"),
  check(n$ceil_all$ceiling, "0.68"), check(n$ceil_all$ceiling_lo, "0.47"), check(n$ceil_all$ceiling_hi, "0.82"),
  check(n$ceil_out$ceiling, "0.74"), check(n$ceil_int$ceiling, "0.53"), check(n$ceil_trust$ceiling, "0.91"),
  check(n$r_out, "0.48"), check(n$r_out_ci[1], "0.23"), check(n$r_out_ci[2], "0.62"),
  check(n$r_int, "0.22"), check(n$r_int_ci[1], "0.10"), check(n$r_int_ci[2], "0.32"),
  check(n$r_trust, "0.21"), check(n$r_trust_ci[1], "0.09"), check(n$r_trust_ci[2], "0.32"),
  check(n$below_ceiling, "34"),
  check(n$abs_pred, "2.64"), check(n$abs_human, "1.05"), check(100 * n$larger, "77"), check(100 * n$double, "44"),
  check(n$rmse, "3.09"), check(n$rmse_zero, "1.40"), check(n$worse_than_zero, "43"),
  check(n$beta, "0.47"), check(n$beta_below1, "56"), check(n$n_sig, "14"),
  check(by_kind$Forecasts$r, "0.53"), check(by_kind$Personas$r, "0.38"),
  check(by_kind$Forecasts$n, "31"), check(by_kind$Personas$n, "35"),
  check(by_kind$Forecasts$r_outcomes, "0.57"), check(by_kind$Personas$r_outcomes, "0.41"),
  check(by_kind$Forecasts$r_interventions, "0.24"), check(by_kind$Personas$r_interventions, "0.20"),
  check(by_kind$Forecasts$informed, "24"), check(by_kind$Personas$informed, "9"),
  check(by_kind$Forecasts$capable, "26"), check(by_kind$Personas$capable, "9"),
  check(by_kind$Forecasts$abs_pred, "1.38"), check(by_kind$Personas$abs_pred, "3.76"),
  check(by_kind$Forecasts$better_than_zero, "22"), check(by_kind$Personas$better_than_zero, "1"),
  check(by_kind$Forecasts$r_trust, "0.18"), check(by_kind$Personas$r_trust, "0.24"),
  check(n$both_n, "5"), check(n$both[["Forecasts"]], "0.44"), check(n$both[["Personas"]], "0.46"),
  check(mod("Forecasts", "Multiple models"), "0.57"), check(mod("Forecasts", "Single model"), "0.50"),
  check(mod("Personas", "Multiple models"), "0.45"), check(mod("Personas", "Single model"), "0.36"),
  check(n$calib_n, "19"), check(n$calib_teams, "10"), check(n$calib_large, "9"), check(n$calib_small, "10"),
  check(n$calib_miss, "0.49"), check(n$uncalib_miss, "0.70"),
  check(n$vr_kind$vr[n$vr_kind$kind == "Personas"], "0.69"), check(n$vr_kind$vr[n$vr_kind$kind == "Forecasts"], "0.96"),
  check(n$vr_below1, "28"), check(n$vr_n, "34"),
  check(n$sub_r, "0.01"), check(n$sub_max, "0.17"), check(n$sub_n, "44"),
  check(n$sub_tested, "4096"), check(n$sub_sig, "22"),
  check(n$var_obs, "1.60"), check(n$var_noise, "0.85"), check(n$split_share, "0.48"), check(n$split_r, "0.32"))
print(content); print(n$rank_rho); print(n$r_unexposed); print(n$kind_unexposed); print(n$exposed_n)
print(outcome_tbl |> select(label, ceiling, mean_r)); print(intervention_tbl |> select(label, ceiling, mean_r), n = 16)
message(sum(ok), " of ", length(ok), " numbers agree with the manuscript")
if (!all(ok)) stop("Numbers differ from the manuscript, see above")

saveRDS(list(n = n, scores = scores |> select(-team_id, -submission_id), pairs = pairs_list, human = human,
             outcome_tbl = outcome_tbl, outcome_r = outcome_r, spread = spread, intervention_tbl = intervention_tbl,
             outcome_labels = outcome_labels),
        here::here("slides/2026-12-17_conference/slide_data.rds"))
