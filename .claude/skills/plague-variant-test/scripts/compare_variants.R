# Compares plague-HMM variants fitted by run_variant.R with the pipeline's stored model.
#
# Usage, from the project root:
#   Rscript .claude/skills/plague-variant-test/scripts/compare_variants.R <variant_dir> [<variant_dir> ...]
#
# Prints, baseline first then each variant:
#   1. one-season-ahead hindcast skill (onset_lead, state-season mean, pre-2013 "hindcast" era) -- the
#      primary test -- pooled and within-state AUC with intervals, then by state;
#   2. the other hindcast predictors' within-state AUC, both eras;
#   3. fit statistics (only comparable between models fitted to the same rows);
#   4. each state's mean probability by season, and the medium state's seasonal range;
#   5. transition coefficients that differ from the baseline's.

# Probability that a flagged case outranks an unflagged one (ties count half); NA without both kinds.
# Arguments: score -- numeric predictor; flag -- 0/1 outcome.
auc <- function(score, flag) {
  keep <- !is.na(score) & !is.na(flag)
  score <- score[keep]
  flag <- flag[keep]
  n_pos <- sum(flag == 1)
  n_neg <- sum(flag == 0)
  if (n_pos == 0 || n_neg == 0) return(NA_real_)
  # Mann-Whitney form of the AUC, from mid-ranks.
  (sum(rank(score)[flag == 1]) - n_pos * (n_pos + 1) / 2) / (n_pos * n_neg)
}

# One-season-ahead onset AUC within each state, for one set of hindcast scores.
# Arguments: scores -- score_plague_hindcast()'s output; era -- "hindcast" or "anchored era".
# Returns a named vector, one AUC per state.
onset_lead_by_state <- function(scores, era = "hindcast") {
  d <- scores$state_year[scores$state_year$era == era, ]
  vapply(split(d, d$state), function(s) auc(s$onset_lead_mean, s$flag), numeric(1))
}

# Mean probability of each state in each season (as run_variant.R's state_share_by_season()).
state_share_by_season <- function(hmm, season) {
  probs <- hmm$state_probs()
  shares <- apply(probs, 2, function(p) tapply(p, as.character(season), mean))
  colnames(shares) <- paste0("state", seq_len(ncol(probs)))
  shares
}

suppressMessages({
  library(targets)
  library(dplyr)
  library(hmmTMB)
})
options(width = 200)

variant_dirs <- commandArgs(trailingOnly = TRUE)
if (length(variant_dirs) == 0) stop("Usage: compare_variants.R <variant_dir> [<variant_dir> ...]")

# A variant whose fit never finished has no result.rds: its run.log says why.
no_result <- variant_dirs[!file.exists(file.path(variant_dirs, "result.rds"))]
if (length(no_result) > 0) stop("No result.rds in: ", paste(no_result, collapse = ", "), " -- the fit did not finish; read its run.log.")

# The pipeline's stored model, in the same shape as a variant's result.rds.
baseline_hmm <- tar_read(plague_hmm)
baseline_data <- tar_read(hmm_data)
baseline <- list(
  description      = "pipeline model (stored plague_hmm)",
  n_rows           = nrow(baseline_data),
  n_paddocks       = dplyr::n_distinct(baseline_data$ID),
  fit_stats        = attr(baseline_hmm, "fit_stats"),
  transition_coefs = baseline_hmm$hid()$coeff_fe()[, 1],
  state_by_season  = state_share_by_season(baseline_hmm, baseline_data$season),
  hindcast_scores  = tar_read(plague_hindcast_scores)
)

# Every model compared, baseline first, named by its folder.
results <- c(list(baseline = baseline), setNames(lapply(variant_dirs, function(d) readRDS(file.path(d, "result.rds"))), basename(normalizePath(variant_dirs))))
# Variants whose hindcast hasn't finished (result.rds saved after the fit only) are compared on the fit alone.
has_scores <- vapply(results, function(r) !is.null(r$hindcast_scores), logical(1))

cat("\nModels\n")
for (nm in names(results)) cat(sprintf("  %-28s %s\n", nm, results[[nm]]$description))

cat("\n1. One-season-ahead skill: onset_lead (state-season mean), pre-2013 hindcast era -- higher is better\n")
lead <- bind_rows(lapply(names(results)[has_scores], function(nm) {
  s <- results[[nm]]$hindcast_scores$scores
  s <- s[s$predictor == "onset_lead" & s$stat == "mean" & s$era == "hindcast", ]
  by_state <- onset_lead_by_state(results[[nm]]$hindcast_scores)
  tibble(model = nm,
         within_state_auc = sprintf("%.3f (%.2f-%.2f)", s$auc_within, s$auc_within_lcl, s$auc_within_ucl),
         pooled_auc       = sprintf("%.3f (%.2f-%.2f)", s$auc, s$auc_lcl, s$auc_ucl)) |>
    bind_cols(as_tibble(as.list(round(by_state, 3))))
}))
print(as.data.frame(lead), row.names = FALSE)

cat("\n2. Within-state AUC, every predictor (state-season mean)\n")
other <- bind_rows(lapply(names(results)[has_scores], function(nm) {
  s <- results[[nm]]$hindcast_scores$scores
  s[s$stat == "mean", ] |> transmute(model = nm, key = paste(predictor, ifelse(era == "hindcast", "pre2013", "anchored"), sep = "_"), auc_within = round(auc_within, 3))
})) |> tidyr::pivot_wider(names_from = key, values_from = auc_within)
print(as.data.frame(other), row.names = FALSE)

cat("\n3. Fit statistics\n")
fit <- bind_rows(lapply(names(results), function(nm) {
  r <- results[[nm]]
  tibble(model = nm, rows = r$n_rows, paddocks = r$n_paddocks, objective = round(r$fit_stats$objective, 2), loglik = round(r$fit_stats$loglik, 2),
         aic = round(r$fit_stats$aic, 1), edf = round(r$fit_stats$edf, 1), attempts = r$fit_stats$attempts)
}))
print(as.data.frame(fit), row.names = FALSE)
# Likelihoods are only comparable on identical rows and streams.
if (n_distinct(fit$rows) > 1) cat("  Row counts differ: objective, log-likelihood and AIC are NOT comparable between these models.\n")
cat("  A variant that adds or drops an observation stream changes the likelihood's data too: compare on skill, not AIC.\n")

cat("\n4. Mean state probability by season (the medium state, state2, shouldn't track the seasons)\n")
for (nm in names(results)) {
  shares <- results[[nm]]$state_by_season
  # Seasons in calendar order where present.
  shares <- shares[intersect(c("Summer", "Autumn", "Winter", "Spring"), rownames(shares)), , drop = FALSE]
  cat(sprintf("  %s -- state2 seasonal range %.3f\n", nm, diff(range(shares[, 2]))))
  print(round(shares, 3))
}

cat("\n5. Transition coefficients differing from the baseline by more than 0.05 (or absent from one model)\n")
for (nm in setdiff(names(results), "baseline")) {
  b <- baseline$transition_coefs
  v <- results[[nm]]$transition_coefs
  all_names <- union(names(b), names(v))
  d <- tibble(coefficient = all_names, baseline = unname(b[all_names]), variant = unname(v[all_names])) |>
    filter(is.na(baseline) | is.na(variant) | abs(variant - baseline) > 0.05) |>
    mutate(across(c(baseline, variant), ~ round(.x, 3)))
  cat(sprintf("  %s: %d of %d\n", nm, nrow(d), length(all_names)))
  if (nrow(d) > 0) print(as.data.frame(d), row.names = FALSE)
}
