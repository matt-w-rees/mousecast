---
name: plague-variant-test
description: Test one variant of the plague HMM (Section E) against the pipeline model -- a changed transition or observation formula, a new covariate, a new observation stream, different model data or anchors. Fits the variant in a fresh process with the pipeline's own settings, runs the grid hindcast, and compares one-season-ahead hindcast skill, fit statistics, seasonal state shares and coefficients with the stored baseline. Use whenever the user asks to test, try, compare or screen a change to the plague model, before writing any new fit or hindcast script.
---

# Plague HMM variant test

Two scripts do the whole test. Do not write a new fit/hindcast/scoring script for a variant: write a `variant.R` and run these.

- `scripts/run_variant.R <variant_dir>`: fit, hindcast, score. Saves `result.rds` and `model.rds` in the variant's folder.
- `scripts/compare_variants.R <variant_dir> [...]`: prints the comparison with the stored pipeline model.

Both run from the project root and read the `targets` store.

## Steps

1. **Check the baseline is current.** The comparison is against the stored `plague_hmm` and `plague_hindcast_scores`. If `_targets.R`, an `r/e_*.R` function or the data changed since they were built, the user needs a `tar_make()` first. Never run a variant while `tar_make()` is running.
2. **Create the variant folder** `tmp/<short_name>_test/` (`tmp/` is git-ignored) with a `variant.R` (below).
3. **Run it in the background**, one variant at a time, logging to the folder:
   `Rscript .claude/skills/plague-variant-test/scripts/run_variant.R tmp/<short_name>_test > tmp/<short_name>_test/run.log 2>&1`
   Expect roughly 5 to 15 minutes for the fit (more with extra paddocks or attempts) and about 20 for the hindcast.
4. **Compare**: `Rscript .claude/skills/plague-variant-test/scripts/compare_variants.R tmp/<short_name>_test`
5. **Report** in the order under "Judging a variant".

## Writing variant.R

It is sourced after every `r/` function is loaded, and must define `overrides`: a named list mapping pipeline target names to replacement objects. Everything not overridden is the pipeline's. `run_target_command(name, overrides)` is available to rebuild a target from changed inputs with the pipeline's own command.

```r
# One line saying what changes (printed in the comparison).
description <- "soil moisture anomaly added to low -> medium"

# The pipeline's transition model with one term added.
transition_model <- targets::tar_read(hmm_transition_model)
transition_model[["1>2"]] <- c(transition_model[["1>2"]], "soil_moisture_anomaly_scaled")  # check the list's real structure first

overrides <- list(hmm_transition_model = transition_model)
```

Common overrides: `hmm_transition_model`, `hmm_observation_model`, `plague_transition_fixed`, `hmm_data`, `plague_state_anchors`. Read the target's current value (`targets::tar_read()`) and its definition in `_targets.R` before changing it; do not guess its structure. `overrides <- list()` refits the baseline, useful for checking run-to-run variation.

For a variant that changes the model data, rebuild it with the pipeline's command so every setting carries over:

```r
anchors <- run_target_command("plague_state_anchors", list(survey_state_wide = my_panel))
overrides <- list(hmm_data = run_target_command("hmm_data", list(plague_state_anchors = anchors)))
```

A covariate the pipeline's `plague_hindcast` command doesn't already pass as a raster needs `run_hindcast <- function(hmm) { ... }` in `variant.R`, calling `hindcast_plague_occurrence()` with the extra raster added to the list. A new `_scaled` covariate must also be in `hmm_data`'s scaling (`build_hmm_data()`'s `scaled` argument).

## Judging a variant

Lead with one-season-ahead hindcast skill; the model's job is early warning, and in-sample fit can improve without improving it.

1. **One-season-ahead skill** (section 1 of the comparison): `onset_lead` within-state AUC in the pre-2013 hindcast era, overall and by state. NSW and Queensland are the weak states, so say what happens there. The intervals are wide (29 flagged state-years); a difference under about 0.01 is no change.
2. **Seasonal check** (section 4): the medium state must not track seasonal peaks. A variant that widens state 2's seasonal range is suspect even if skill holds.
3. **Coefficients** (section 5): signs against ecological expectation; anything near the validity limits (|coefficient| approaching 12) means the term is not identified.
4. **Fit statistics** last. Objective and log-likelihood are comparable only between models fitted to the same rows and streams; the script says when they are not. hmmTMB's AIC/edf are unreliable for models with random effects or smooths, so prefer the objective.

A variant that adds anchors or anchored paddocks looks stronger in-sample by construction; only the pre-2013 era is held out.

## Rules that are easy to break

- **One fit per fresh process, never in parallel.** `run_variant.R` uses the pipeline's `fit_plague_hmm_subprocess()`, which already does this per attempt. Do not start two variants at once.
- **Fit statistics come from the fitting process.** `AIC()`/`logLik()` on a model reloaded from disk crash R. Use `attr(hmm, "fit_stats")`, which `result.rds` holds.
- **`offset()` in a formula is not an hmmTMB offset**; `fit_plague_hmm()` translates it into a coefficient fixed at 1. Binomial size is fixed per state.
- **Transitions use current-season covariates**, not `_lag1` (the transition already links this season's covariates to next season's state).
- **Keep the queue short.** Specify a variant from ecological expectation and test it once; do not queue families of near-identical fits. Seasonal or regional variation belongs in detection (observation) terms, not transitions.
- **Do not edit `_targets.R` or `r/e_fit_plague_hmm.R` to test something.** Editing them invalidates the stored model. Only switch the pipeline over once the user adopts the variant, then record the outcome in `r/e_fit_plague_hmm.R`'s header and `quarto_reports/plague_model_summary.qmd`.
