# Fits one variant of the plague HMM, hindcasts it and scores the hindcast, using the pipeline's own
# target commands from _targets.R with some upstream targets swapped for the variant's versions. So a
# variant differs from the pipeline model only in what its variant.R overrides; anchors, fitting
# settings (fresh subprocess per attempt, validity checks, best of several fits), hindcast and scoring
# are all the pipeline's.
#
# Usage, from the project root, when no tar_make() is running:
#   Rscript .claude/skills/plague-variant-test/scripts/run_variant.R <variant_dir>
#
# <variant_dir>/variant.R is sourced after every pipeline function is loaded. It must define
#   overrides     named list: pipeline target name -> replacement object (e.g. hmm_transition_model,
#                 hmm_observation_model, hmm_data, plague_transition_fixed). list() refits the baseline.
# and may define
#   description   one line saying what the variant changes (printed by compare_variants.R)
#   run_hindcast  function(hmm) returning a hindcast, for variants whose covariates the pipeline's
#                 plague_hindcast command doesn't pass (default: that command, with the overrides)
# variant.R can call run_target_command(name, overrides) itself, e.g. to rebuild hmm_data from an
# overridden upstream target.
#
# Saves into <variant_dir>: result.rds (compact results, read by compare_variants.R) and model.rds
# (model data, fitted model and hindcast). result.rds is written once after the fit and again after
# the hindcast, so a hindcast failure doesn't lose the fit.

# Runs one pipeline target's command with some of its upstream targets swapped.
# Arguments: name -- the target; overrides -- named list of replacement upstream objects.
# Every other upstream target the command refers to is read from the targets store.
# Returns the command's result.
run_target_command <- function(name, overrides = list()) {
  command <- parse(text = manifest$command[manifest$name == name])[[1]]
  env <- new.env(parent = globalenv())
  # Each target the command refers to: the variant's replacement if given, otherwise the stored one.
  for (upstream in intersect(all.vars(command), manifest$name)) {
    assign(upstream, if (upstream %in% names(overrides)) overrides[[upstream]] else targets::tar_read_raw(upstream), envir = env)
  }
  eval(command, env)
}

# Mean probability of each state in each season, across paddock-seasons (rows: seasons; columns: states).
# The medium state shouldn't swing with the seasons -- compare_variants.R reports its range.
# Arguments: hmm -- fitted model; season -- the model data's season column, one value per row.
state_share_by_season <- function(hmm, season) {
  probs <- hmm$state_probs()
  # One row per season, each column the mean of that state's probability over the season's rows.
  shares <- apply(probs, 2, function(p) tapply(p, as.character(season), mean))
  colnames(shares) <- paste0("state", seq_len(ncol(probs)))
  shares
}

suppressMessages({
  library(targets)
  library(dplyr)
  library(hmmTMB)
})

# The variant's folder, from the command line.
variant_dir <- commandArgs(trailingOnly = TRUE)[1]
if (is.na(variant_dir) || !file.exists(file.path(variant_dir, "variant.R"))) stop("Usage: run_variant.R <variant_dir>, holding a variant.R")
t0 <- Sys.time()

# A pipeline run that is under way (or was interrupted) leaves targets marked "dispatched": the stored baseline may then be stale.
unfinished <- tar_progress() |> filter(progress == "dispatched") |> pull(name)
if (length(unfinished) > 0) warning("Targets left unfinished by the last tar_make(): ", paste(unfinished, collapse = ", "), " -- the stored baseline may be out of date.")

# Every pipeline function (the same set tar_source() loads).
for (f in list.files("r", pattern = "[.]R$", full.names = TRUE)) source(f)

# Each pipeline target's command, as written in _targets.R.
manifest <- tar_manifest(fields = command)

# The variant's definition: overrides, and optionally description and run_hindcast.
description <- basename(normalizePath(variant_dir))
run_hindcast <- NULL
source(file.path(variant_dir, "variant.R"))
if (!exists("overrides") || !is.list(overrides)) stop("variant.R must define a named list called overrides")
unknown <- setdiff(names(overrides), manifest$name)
if (length(unknown) > 0) stop("overrides names that aren't pipeline targets: ", paste(unknown, collapse = ", "))

# The model data this variant is fitted to: its own if overridden, otherwise the pipeline's.
hmm_data <- if ("hmm_data" %in% names(overrides)) overrides$hmm_data else tar_read(hmm_data)
cat(sprintf("Variant: %s\nModel data: %d rows, %d paddocks\n", description, nrow(hmm_data), n_distinct(hmm_data$ID)))

# Fit by the pipeline's own plague_hmm command (fit_plague_hmm_subprocess(): fresh process per attempt).
hmm <- run_target_command("plague_hmm", overrides)
fit_stats <- attr(hmm, "fit_stats")
cat(sprintf("Fit: objective %.2f | logLik %.2f | AIC %.1f | edf %.1f | attempts %s\n",
            fit_stats$objective, fit_stats$loglik, fit_stats$aic, fit_stats$edf, fit_stats$attempts))

# Results so far, saved before the hindcast.
result <- list(
  description     = description,
  hmmtmb_version  = as.character(packageVersion("hmmTMB")),
  run_time        = t0,
  overridden      = names(overrides),
  n_rows          = nrow(hmm_data),
  n_paddocks      = n_distinct(hmm_data$ID),
  fit_stats       = fit_stats,
  # Fixed-effect coefficients of the transitions and of the observation streams.
  transition_coefs  = hmm$hid()$coeff_fe()[, 1],
  observation_coefs = hmm$obs()$coeff_fe()[, 1],
  state_by_season   = state_share_by_season(hmm, hmm_data$season),
  minutes_fit       = as.numeric(difftime(Sys.time(), t0, units = "mins"))
)
saveRDS(result, file.path(variant_dir, "result.rds"))
saveRDS(list(hmm_data = hmm_data, hmm = hmm), file.path(variant_dir, "model.rds"))

# Grid hindcast: the variant's own function if it gave one, otherwise the pipeline's command on the variant's model.
hindcast <- if (is.function(run_hindcast)) run_hindcast(hmm) else run_target_command("plague_hindcast", c(overrides, list(plague_hmm = hmm)))
# Scores by the pipeline's own command.
result$hindcast_scores <- run_target_command("plague_hindcast_scores", c(overrides, list(plague_hindcast = hindcast)))
result$minutes_total <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
saveRDS(result, file.path(variant_dir, "result.rds"))
saveRDS(list(hmm_data = hmm_data, hmm = hmm, hindcast = hindcast), file.path(variant_dir, "model.rds"))
cat(sprintf("Done in %.1f min. Compare with: Rscript .claude/skills/plague-variant-test/scripts/compare_variants.R %s\n", result$minutes_total, variant_dir))
