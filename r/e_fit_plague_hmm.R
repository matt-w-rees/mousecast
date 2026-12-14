# Pastes a vector of model terms into a one-sided formula string, e.g. c("season", "ae_zone_adj")
# -> "~ season + ae_zone_adj"; "1" alone gives an intercept-only "~ 1". offset(<covariate>) terms are
# written as the plain covariate, since hmmTMB silently drops offset() -- fit_plague_hmm() fixes that
# covariate's coefficient at 1 instead (offset_variables() below finds them).
paste_formula <- function(terms) {
  paste("~", paste(sub("^offset\\((.*)\\)$", "\\1", terms), collapse = " + "))
}

# The covariates written as offset(<covariate>) in a vector of model terms.
offset_variables <- function(terms) {
  sub("^offset\\((.*)\\)$", "\\1", grep("^offset\\(", terms, value = TRUE))
}

# TRUE if a coefficient (a coeff_fe() name with stream/parameter/state stripped, e.g.
# "ae_zone_adjNSW N" or "seasonAutumn:cropping_systemsorghum") belongs to covariate v: one of its
# ":"-separated parts is v itself (numeric) or v followed by one of v's factor levels. Matching on
# the actual levels means "soil_moisture" can't also match "soil_moisture_anomaly".
coef_uses_variable <- function(coef, v, data) {
  parts <- strsplit(coef, ":", fixed = TRUE)[[1]]
  level_match <- is.factor(data[[v]]) & startsWith(parts, v) & substring(parts, nchar(v) + 1) %in% levels(data[[v]])
  any(parts == v | level_match)
}

# Builds hmmTMB's observation fixpar vector from one rule, so every coefficient's treatment follows
# from the model specification in _targets.R rather than hand-written lists:
#   - offset covariates: fixed at 1 (NA here, seeded to 1 before fitting);
#   - intercepts and each stream's state-specific terms: one value per state (what tells the states apart),
#     except that a stream's tied_states (per parameter, e.g. chew-card prob in medium and plague) share one;
#   - every other covariate term: one value shared by both states (a detection effect);
#   - and in every case one value shared across the four chew-card blocks, which are replicates of
#     the same card-reading process (stream_key maps each block to "chewcard").
# Coefficients sharing a value get the same integer id (hmmTMB's "estimated to a common value");
# a coefficient with nothing to share with is left out (freely estimated). Parameters the family
# itself holds fixed (the chew-card binomial size) are left out too, so a tie can't free them.
#
# Arguments:
#   row_names             rownames(obs$coeff_fe()), "<stream>.<parameter>.state<k>.<coefficient>"
#   data                  the model data (for factor levels)
#   stream_key            named vector mapping each hmmTMB stream to its specification name
#   state_specific_terms  named list, per specification name (e.g. "burrow_count", "chewcard"), of the
#                         covariates estimated separately in each state
#   offset_terms          covariates whose coefficient is fixed at 1
#   fixed_params          named list, per stream, of the parameters its family holds fixed
#   tied_states           optional named list, per specification name, of named lists per parameter of
#                         states whose intercepts (and state-specific terms) share one value, e.g.
#                         list(chewcard = list(prob = c(2, 3))) -- for a stream that can't tell those
#                         states apart (default NULL: none)
#
# Returns a named vector for Observation$update_fixpar(): NA (fixed) or an integer tie id.
observation_fixpar <- function(row_names, data, stream_key, state_specific_terms, offset_terms, fixed_params, tied_states = NULL) {
  stream <- sub("^([^.]+)\\..*$", "\\1", row_names)
  param  <- sub("^[^.]+\\.([^.]+)\\..*$", "\\1", row_names)
  state  <- sub("^[^.]+\\.[^.]+\\.state([0-9]+)\\..*$", "\\1", row_names)
  coef   <- sub("^[^.]+\\.[^.]+\\.state[0-9]+\\.", "", row_names)

  # Each coefficient's specification name (the four chew-card blocks share "chewcard").
  key_stream <- unname(stream_key[stream])

  # Fail loudly if a named offset or state-specific term matches no coefficient (e.g. a typo), since
  # it would otherwise silently become an ordinary tied term.
  for (v in offset_terms) {
    if (!any(vapply(coef, coef_uses_variable, logical(1), v = v, data = data))) {
      stop("fit_plague_hmm(): offset term '", v, "' is in no observation formula.")
    }
  }
  for (k in names(state_specific_terms)) {
    for (v in state_specific_terms[[k]]) {
      if (!any(vapply(coef[key_stream == k], coef_uses_variable, logical(1), v = v, data = data))) {
        stop("fit_plague_hmm(): state-specific term '", v, "' is in no ", k, " formula.")
      }
    }
  }

  # Parameters the family holds fixed: left to hmmTMB.
  is_family_fixed <- mapply(function(st, pa) pa %in% fixed_params[[st]], stream, param)
  # Offsets: fixed, not estimated.
  is_offset <- coef %in% offset_terms
  # Intercepts and state-specific terms keep the state in their grouping key; everything else drops
  # it, so both states share one value.
  is_state_specific <- coef == "(Intercept)" |
    mapply(function(cf, k) any(vapply(state_specific_terms[[k]], coef_uses_variable, logical(1), coef = cf, data = data)),
           coef, key_stream)
  # Each coefficient's state in its grouping key: its own state, or the joined set of states it is tied
  # with (tied_states), so tied states' coefficients share a key.
  state_key <- mapply(function(k, pa, st) {
    tied <- tied_states[[k]][[pa]]
    if (!is.null(tied) && as.integer(st) %in% tied) paste(sort(tied), collapse = "+") else st
  }, key_stream, param, state, USE.NAMES = FALSE)
  key <- ifelse(is_state_specific,
                paste(key_stream, param, state_key, coef),
                paste(key_stream, param, coef))

  # One integer id per key shared by two or more coefficients.
  shared <- !is_offset & !is_family_fixed & key %in% key[duplicated(key)]
  tie_ids <- match(key[shared], unique(key[shared]))
  c(stats::setNames(rep(NA, sum(is_offset)), row_names[is_offset]),
    stats::setNames(tie_ids, row_names[shared]))
}

# Build and fit the two-state (not-plague / plague) hidden Markov model
# (hmmTMB) described in CLAUDE.md's "Section D" plan: per-paddock time
# series (hmmTMB's own ID mechanism), semi-supervised via the "state" column
# build_hmm_data() (r/e_build_hmm_data.R) produces, covariate-driven
# transition probabilities, conditionally-independent observation streams.
#
# This same function is meant to serve both first and second pass (CLAUDE.md)
# -- a zone random effect would be added purely via transition_formula's own
# mgcv syntax (s(ae_zone, bs = "re") for a random intercept, s(ae_zone, by =
# <covariate>, bs = "re") for a random slope -- hmmTMB's own formula-syntax
# vignette), on the exact same hmm_data, no other change needed here.
#
# The second pass was originally attempted and parked (2026-08 early): neither ae_zone (8 groups)
# nor grdc_subregion (18 groups, within the same eastern_state_zones filter) converged cleanly as
# the random-effect grouping variable -- both hit "false convergence" (nlminb code 8) with
# implausible coefficients (logit-scale values in the +-10-30 range, some individual group
# deviations past +-20), and the full intercept+slope spec sometimes silently returned hmmTMB's
# own untouched default values instead of a real fit (same convergence=0 message, easy to mistake
# for success). Trying grdc_subregion instead of ae_zone was in case *more* groups stabilised
# things (random effects generally benefit from more groups to pool across) -- it didn't; results
# got worse (larger SDs, more extreme deviations). Diagnosed at the time as sparse anchor data per
# group being the real constraint, not group count.
#
# That diagnosis turned out to be WRONG, or at least incomplete -- corrected 2026-08, same day as
# the trap_count/burrow_count/chewcard_count family review above. Investigating whether
# rain_whiplash_trough_to_peak also varies spatially (same idea as soil_moisture x zone) surfaced
# that ae_zone's own "Qld Central" has zero plague anchors AND zero real observations of any kind
# since 2008 (confirmed live, r/e_build_hmm_data.R's exclude_zones header) -- and testing a
# soil_moisture x ae_zone FIXED interaction (not yet the random effect) with Qld Central still
# included reproduced exactly the "formal convergence, one degenerate coefficient" failure mode
# above: Qld Central's own interaction term alone blew up to -17.76 while every other zone's stayed
# in a plausible -3 to 9 range. Excluding Qld Central via build_hmm_data()'s new exclude_zones
# argument and re-running the SAME tests that failed before: every one of them now converges
# cleanly with no blow-ups -- soil_moisture x ae_zone (fixed interaction, AIC 17830.8 -> 17682.3),
# rain_whiplash_trough_to_peak x ae_zone (fixed interaction, AIC -> 17692.8, tightest coefficients
# of any zone-augmented test), a soil_moisture random INTERCEPT on ae_zone (AIC -> 17747.8, zone
# deviations -0.76 to +0.41, lambda ~5.3 -- nothing like the previous +-20 blow-ups), and a
# soil_moisture random intercept+SLOPE on ae_zone (AIC 17805.0, worse than intercept-only, but its
# own slope deviations independently reproduce the same NSW-positive/SA-negative regional split the
# fixed interaction showed). Sparse anchor data per group was real (Qld Central genuinely does have
# the least data of any zone) but was not, on its own, why every zone-augmented model failed --
# one specific zero-anchor, zero-recent-observation zone was.
#
# ADOPTED (2026-08): plague_hmm_second_pass (_targets.R) uses ~ rain_whiplash_trough_to_peak +
# gpp_rolling6 + soil_moisture + s(ae_zone, bs = "re") -- random intercept only, not slope, since
# the slope version's worse AIC and lack of an independent diagnosis over the fixed interaction +
# intercept-only combination didn't justify the added complexity (still worth revisiting once more
# anchor data accumulates). This is now the model plague_risk_map predicts from
# (r/e_predict_plague_risk.R, which needed a genuine per-cell ae_zone value added to its own
# newdata construction as a result -- see that file's own header) and quarto_reports/
# plague_model_summary.qmd's primary model throughout. plague_hmm_first_pass/plague_hmm_unsupervised
# remain in the pipeline as the fixed-effect-only comparison baseline, not as the recommended fit.
# One side effect worth flagging: soil_moisture's own S1->S2 (entering plague) coefficient flips
# sign once the zone term is in (from negative in plague_hmm_first_pass to positive in
# plague_hmm_second_pass, now agreeing with rain_whiplash_trough_to_peak/gpp_rolling6) -- a real,
# substantive finding suggesting the pooled national coefficient was confounding a genuine effect
# with unmodelled zone-to-zone variation, not just numerical noise, though soil_moisture still
# hasn't had rain_whiplash_trough_to_peak's own real-occurrence validation treatment either way.
# grdc_subregion (the finer 18-group alternative) hasn't been retested since -- worth a follow-up
# if zone-level pooling ever looks too coarse; see quarto_reports/plague_model_summary.qmd's own
# "Zone-specific deviations" section for the full coefficient table and regional interpretation.
#
# A non-linear factor-smooth per zone (mgcv's s(<covariate>, ae_zone, bs = "fs", k = 4) -- each
# zone gets its own wiggly curve, not just its own linear slope, still pooled toward a common shape
# via one shared smoothing parameter) was tried next (2026-08) as a richer alternative to the random
# slope above, and reverted the same day: every variant failed, more decisively than the pre-Qld-
# Central attempts. rain_whiplash_trough_to_peak alone as a factor-smooth: "false convergence"
# (nlminb code 8), AIC NaN, its own smoothing parameter (lambda) exploded to ~1e300 (the optimiser's
# way of forcing the whole smooth back to exactly flat -- confirmed live, every basis coefficient
# came out 0), while soil_moisture's plain coefficient blew out to 89.8 compensating. Adding the
# already-adopted s(ae_zone, bs = "re") intercept alongside it didn't help -- same lambda blow-up,
# plus gpp_rolling6/the intercepts also distorted (S2>S1 intercept 30.9). Factor-smoothing BOTH
# rain_whiplash_trough_to_peak and soil_moisture together was the most deceptive failure: it
# reported clean convergence (code 0), but every lambda sat at exactly 1 (the untouched starting
# value, never actually optimised), gpp_rolling6 collapsed to exactly 0.000, and the S1>S2/S2>S1
# intercepts came out IDENTICAL (-2.197 both) -- the two hidden states had become indistinguishable,
# a fully degenerate fit despite the "success" code. AIC 55457, roughly 3x every other model this
# session. Root cause: a k = 4 non-linear curve per zone per transition asks for far more
# curve-shape information than ~287 plague-onset anchors (r/c_anchor_plague_state.R) can identify --
# a genuine over-parameterisation relative to anchor VOLUME, not the one-dead-zone problem the
# earlier linear attempts hit. The linear s(ae_zone, bs = "re")/fixed-interaction structure already
# adopted stays the right level of complexity for the current data; revisit non-linear zone effects
# only alongside a real increase in anchor volume, not before.
#
# A pooled LINEAR random slope on rain_whiplash_trough_to_peak (s(ae_zone, by =
# rain_whiplash_trough_to_peak, bs = "re"), matching soil_moisture's own random-slope treatment
# above) was tried next (2026-08), as a lower-complexity alternative to the failed factor-smooths --
# also unstable, just differently: alone, it hit "false convergence" (nlminb code 8) with NaN
# standard errors (sqrt(diag(object$cov.fixed)) producing NaNs) and an AIC of -28792 -- ~46,000
# points off every working model this session, despite individually plausible-looking zone
# deviations, a genuinely broken fit rather than a real result. Combining it with soil_moisture's
# own random slope reproduced the exact identical-intercepts collapse the double factor-smooth
# produced (lambda pinned at exactly 1 for every term, fixed coefficients collapsed to 0 or a shared
# -2.197, AIC 55164.68). Unlike soil_moisture's own random slope (which converges cleanly alone --
# see above), rain_whiplash_trough_to_peak's random slope is unstable even by itself at the current
# anchor volume.
#
# ADOPTED (2026-08): plague_hmm_third_pass (_targets.R) adds rain_whiplash_trough_to_peak's own
# zone-varying slope as a FIXED interaction instead (rain_whiplash_trough_to_peak +
# rain_whiplash_trough_to_peak:ae_zone, ":" only, not the full "*", so it doesn't duplicate the zone
# intercept s(ae_zone, bs = "re") already supplies) -- unlike the random-slope version, this
# converges cleanly (code 0), with no blow-ups (FE range -3.45 to 3.22, RE range -0.90 to 0.62) and
# a plausible AIC (17751.6, in the same range as plague_hmm_second_pass's 17747.8 and the earlier
# rain_whiplash_trough_to_peak x ae_zone fixed-interaction-only test's 17692.8 -- read loosely given
# hmmTMB's "experimental" AIC flag for RE models). soil_moisture's own sign flip (see
# plague_hmm_second_pass's own note above) reproduces here too, independently confirming it as a
# robust finding rather than an artefact of one specific zone-effect specification. This is now the
# model plague_risk_map predicts from and quarto_reports/plague_model_summary.qmd's primary model
# throughout; plague_hmm_first_pass/plague_hmm_second_pass and their unsupervised counterparts
# remain in the pipeline as comparison baselines for the change. See quarto_reports/
# plague_model_summary.qmd's "Zone-specific deviations" section for the full coefficient tables
# (both the zone intercepts and rain_whiplash_trough_to_peak's own zone slopes) and regional
# interpretation -- the same NSW-vs-SA split now shows up independently across three different
# model specifications (the fixed soil_moisture interaction, the fixed rain_whiplash_trough_to_peak
# interaction, and soil_moisture's own random slope).
#
# min_temp (SILO minimum temperature, season mean, r/b_build_seasonal_raster.R) ADDED (2026-08) as
# plague_hmm_fourth_pass -- re-enabled in Section B (_targets.R) after the OneDrive dataless-file
# blocker that had it temporarily commented out (see r/e_build_hmm_data.R's covariates argument)
# was resolved; hmm_data_first_pass$min_temp confirmed live 100% non-NA (33,135/33,135 rows, range
# 0.6-23.4C) once re-enabled, no new coverage gap to work around. Added as a simple pooled fixed
# effect on top of plague_hmm_third_pass's own formula (no zone interaction tried for it, matching
# gpp_rolling6/soil_moisture's own treatment, unlike rain_whiplash_trough_to_peak) -- tested live
# before committing: converges cleanly (code 0), no blow-ups (FE range -3.02 to 4.72), and a real
# AIC improvement (17751.6 -> 17719.4). Negative for both transitions (S1>S2 -0.066, S2>S1 -0.180 in
# the reference zone) -- warmer minimum temperatures make a season's state MORE persistent either
# way (less likely to enter plague, but also less likely to leave one already underway), not a
# uniformly pro- or anti-plague effect. The "less likely to enter" direction runs against a naive
# "warmer supports more mouse breeding" intuition, but breeding responds to food/cover (the other
# three covariates already in the model) as well as temperature, so this isn't necessarily wrong --
# like soil_moisture, an untested hypothesis, not a confirmed finding, and unlike
# rain_whiplash_trough_to_peak it has had no real-occurrence validation at all yet. Adding it also
# visibly shifted rain_whiplash_trough_to_peak's own reference-zone S2>S1 coefficient (~0 in
# plague_hmm_third_pass to notably negative here) and soil_moisture's own S2>S1 coefficient (1.8 to
# 4.5) -- a real reshuffling of how the existing covariates share credit for leaving plague, not
# just an additive new effect on top of unchanged others.
#
# Prediction-side plumbing needed a genuine design decision, not just a new function argument:
# min_temp's own training covariate (the "min_temp" column above) is a true 3-month WITHIN-SEASON
# mean (build_seasonal_raster()), attached via period_col = "season_year_adj" in paddock_season_covs
# (_targets.R) -- its own source raster (min_temp_seasonal_raster) uses season-grain layer names
# ("Winter-2025"), incompatible with the "<month>_<year>" naming every other prediction raster here
# depends on for r/e_predict_plague_risk.R's own shared-period intersection logic. Used
# min_temp_raster_coarse instead (full monthly grain, same "<month>_<year>" naming as
# rain_whiplash_trough_to_peak) -- a real but minor definitional mismatch (one raw month's own mean
# minimum temperature standing in for that season's own 3-month mean) accepted rather than solved
# properly (e.g. a genuine min_temp rolling-3-month-then-season-end-trimmed raster, mirroring
# gpp_rolling6's own construction) because minimum temperature changes smoothly across a season
# (unlike rainfall or GPP's own sharper swings), so one month's value is a reasonable stand-in, not
# a materially different quantity. See r/e_predict_plague_risk.R's own header for the full detail.
#
# burrow_count's search-effort offset (added 2026-08): burrow_transects_surveyed varies genuinely
# (2, 4 transects most commonly, but 1/3/5/6/8 also occur -- confirmed live, up to an 8x range),
# and each transect is a fixed 100m (CLAUDE.md), so a paddock surveyed with more transects will
# show a proportionally higher raw burrow_total_count for reasons having nothing to do with
# density. hmmTMB's own offset() formula term looked like the obvious fix, but is silently dropped
# -- confirmed live by tracing hmmTMB's own make_matrices() (asNamespace("hmmTMB")$make_matrices):
# it calls mgcv::gam(fit = FALSE) internally and only ever extracts the design-matrix columns
# (gam_setup$X), never gam_setup$offset, so an offset() term simply never reaches the model (a
# genuine package limitation, not a misuse -- confirmed by fitting a burrow_count.mean ~ season +
# offset(log(burrow_metres_searched)) model, which converged "successfully" but gave byte-identical
# coefficients to the no-offset version, and identical fitted means at 100m vs 400m searched).
# The working mechanism instead: add log_burrow_metres_searched (r/e_build_hmm_data.R) as a genuine
# covariate term, seed its coefficient to exactly 1 via Observation$update_coeff_fe(), then fix it
# there (not estimated) via Observation$new(fixpar = ...) -- confirmed live this reproduces true
# offset behaviour (fitted mean scales exactly 4x between 100m and 400m searched, matching the
# 4x effort difference) and leaves every other coefficient/pseudo-residual materially unchanged
# from the no-offset version (this is a detection-effort correction, not a new plague-risk signal).
#
# trap_count's own search-effort offset (added 2026-08, same mechanism, same day as a broader
# family review below): number_functional_traps_session (log_trap_effort, r/e_build_hmm_data.R) is
# already genuine trap-nights, so no unit conversion is needed the way burrow's transect count
# needed x100. The confound is considerably larger than burrow's own: trap-nights ranges 4-827
# (~200x, vs burrow's ~8x, confirmed live), correlates 0.60 with raw trap_count, and the pre-offset
# pseudo-residual itself correlated 0.44 with effort and rose monotonically across effort quartiles
# (0.76 to 1.08). Tested live before committing: converges cleanly (code 0), AIC improves
# substantially (18347.7 -> 18007.2), trap_count.shape goes from a near-degenerate 0.057/1.05
# (state1/state2) to a far more plausible 0.23/1.54 -- much of what looked like extreme
# overdispersion was actually unmodelled effort variation, not a genuine state-driven feature -- and
# the transition coefficients (the plague-risk-relevant part of the model) are materially unchanged.
# It does NOT fix trap_count's own pseudo-residual miscalibration (mean/SD ~unchanged at 0.86/0.41)
# -- consistent with that being a cause shared across all three streams (see "Pseudo-residuals"
# above this section, unresolved), not something either stream's own effort offset was ever going to
# reach.
#
# Family review for trap_count and burrow_count (2026-08, prompted by adding the offsets above):
# trap_count is genuinely proportional data (successes = unique individuals, out of trap-nights
# trials), which raised the question of modelling it as a success RATE rather than an
# effort-offset count -- true binom is already ruled out for the same reason it nearly was for
# chewcard_count (hmmTMB's own binomial "size"/trials parameter is fixed, not covariate-varying, and
# trap-nights' ~200x range can't be standardised down the way chewcard's card count could). The
# natural alternative, a (zero-one-inflated) beta regression on the success rate (result_traps,
# capped at 1.0 -- confirmed live only 1 of 1,196 sessions ever exceeds 1.0, at 1.49, a rare
# multi-catch-per-trap artefact), was tried and abandoned: both "beta" and "zoibeta" are
# non-functional in the installed hmmTMB (v1.1.2) -- confirmed live with $llk() returning
# "Log-likelihood is NaN or infinite at starting parameters" even on a trivial, fully-interior,
# constant response (every row = 0.5, no zeros, no boundary values, ~1 formulas only) that a
# known-good family (pois) evaluates fine under the identical harness. Neither family has an .Rd
# help page or any example anywhere in the installed package -- essentially unexercised in this
# release, the same species of problem already documented below for zinbinom. hnbinom (hurdle
# negative binomial, size/prob/z) was tried next as a genuine alternative that might handle
# trap_count's heavy zero mass (72%) more explicitly than nbinom2's own mean/shape -- it fits fine
# on its own ($llk() returns a real value), but combining it with an effort offset is not viable:
# unlike nbinom2's mean/shape split, hnbinom has no parameter that is BOTH free-to-offset and
# decoupled from the count's own variance, so the offset has to land on "size" (with "prob" held
# fixed, since mean = size*(1-prob)/prob), and confirmed live via a manual pdf domain check that this
# blows size up to ~1240 at high-effort state-2 rows, at which point dnbinom(0, size=1240, prob=0.05)
# underflows to exactly 0 and the hurdle's own truncation math goes NaN. Given nbinom2's fitted
# zero-mass already closely matches the observed hard-decoded zero rate by state (0.838 fitted vs.
# 0.844 observed, state 1; 0.032 vs. 0.006, state 2 -- confirmed live), there's no real zero-inflation
# case left to make anyway. zinbinom was separately confirmed non-improving for burrow_count already
# (see below) for the same underlying reason (nbinom2's own dispersion already absorbs the zero mass
# adequately); the same logic extends to trap_count without needing a repeat live test. Conclusion:
# nbinom2 (mean/shape) remains the right family for BOTH trap_count and burrow_count -- it is the
# only one of the distributions actually usable in this hmmTMB build with a clean, numerically stable
# multiplicative effort offset, which both streams now have.
#
# Observation streams are trap_count + burrow_count (both nbinom2, mean/shape
# parameterisation -- easier to seed sensible initial values with than
# dnbinom's own size/prob) plus chewcard_count (binom, added 2026-08).
# hmmTMB's binomial "size" (trials) parameter is fixed, not covariate-varying
# (confirmed live against the installed package: dist_binom$fixed() returns
# size = TRUE) -- r/e_build_hmm_data.R already standardises every row onto a
# common trials = 10 (first 10 cards only, rows with < 7 actually deployed
# excluded) specifically so this works as one stream, not several
# fixed-size sub-streams. size = c(10, 10) needs a per-state vector, not a
# bare scalar -- confirmed live that a scalar silently mis-broadcasts
# (a "number of items to replace is not a multiple of replacement length"
# warning) even though the fit still nominally runs; a two-element vector
# with the same value in both states is what avoids that.
#
# Genuinely varying trials for chewcard_count (2026-08, reviewed alongside the trap_count/
# burrow_count family review above) was investigated properly rather than assumed impossible, and
# is confirmed structurally absent from this package, three separate ways -- not just an unexplored
# option. (1) mgcv's own standard "varying trials" mechanisms (a `weights` argument, or a
# `cbind(successes, failures)` response) can't reach the real likelihood here at all: traced
# make_matrices() (the only place Observation$new()'s own gam_args argument is consumed) and
# confirmed it calls mgcv::gam(fit = FALSE) with the response REPLACED by a dummy constant
# (cbind(dummy_response = 1, data)) -- that call exists purely to build the covariate design matrix
# for a parameter's own mean-formula (spline/factor columns), never touches the real response, and
# never actually fits anything (fit = FALSE), so weights passed through gam_args would be inert even
# if supplied. (2) The real per-row density is a hardcoded dbinom(x, size, prob, log) call --
# confirmed by tracing dist_binom$pdf() to .Call(C_dbinom, x, size, prob, log) directly -- x is
# always the single response column and size is always a per-state constant sourced from par(),
# confirmed live (as above) that even giving size its own formula referencing a real covariate
# (chewcards_deployed) gets silently ignored, staying at the constant seed value across every row
# regardless of actual cards deployed. There is no code path anywhere for a paired
# (successes, failures) response to reach size. (3) Beta-binomial -- a distribution that would
# sidestep this whole problem by not needing a fixed trials count treated as a free covariate at all
# -- is not implemented in hmmTMB in any released or dev version: absent from the installed
# package's own namespace (v1.1.2, also the latest version on CRAN), and absent from the current
# GitHub master's own R/dist_def.R (29 distributions defined, only "beta" and "zoibeta" as
# continuous-proportion options -- both already confirmed non-functional in this build, see the
# family review above). The first-10-cards restriction (chewcards_detected_first10,
# r/a_data_rapid_session_summary.R) therefore remains the only working mechanism -- confirmed live
# it costs precision, not accuracy: only 13.5% of usable rows (468/3,459) deploy more than 10 cards,
# and even for those, the detection RATE computed from every deployed card is nearly identical to
# the rate from just the first 10 (0.126 vs. 0.125 for 2-transect sessions; 0.128 vs. 0.137 for 3-4
# transect sessions). A genuinely elegant fix would need extra "block" streams (cards 11-20, 21-30,
# 31-40, each its own binom(10) stream, NA where a session didn't deploy that many) -- real,
# non-approximated evidence exploiting hmmTMB's existing multi-stream/missing-data tolerance rather
# than fighting the fixed-trials constraint, with decent sample sizes (466/148/139 rows for blocks
# 2/3/4) -- but needs new columns threaded from r/a_data_rapid_session_summary.R (which still has
# the necessary per-card detail) through several Section A/C functions to reach build_hmm_data(),
# and hmmTMB has no mechanism to tie one stream's coefficients to another's, so the new streams
# would each fit their own independent detection curve rather than sharpening the existing one's
# precision. Parked for now, given the modest, uncertain payoff against that plumbing cost.
#
# All three observation streams get a seasonal detection-side formula (added
# 2026-08, generalised from burrow_count's own season formula which already
# existed): trap effort, active burrow visibility, and chew-card detection
# all plausibly vary through the year for reasons unrelated to the
# underlying (state-driven) mouse population -- ground cover/soil cracking
# for burrows (CLAUDE.md), vegetation/temperature for trap efficiency,
# competing food availability for chew-card uptake. Deliberately on the
# observation side, not the transition formula, since these are detection
# artefacts, not plague-risk drivers. Each stream's own season coefficients
# are estimated separately per state (hmmTMB fits formulas per-state by
# design), so this already captures a season x state interaction for every
# stream, not just a shared main effect -- no separate interaction term
# needed on top. hmmTMB's Observation$new(formulas = ...) takes a nested
# list, outer = stream, inner = parameter (confirmed live via the installed
# package's help); any parameter not listed keeps the ~1 default. Tested
# live before committing (2026-08): converges cleanly (code 0), no
# coefficient blow-up on either the observation or transition side, and
# pseudo-residuals essentially unchanged from the season-only-on-burrow
# version -- unlike trap_count's own earlier ~era attempt (below), season
# didn't reproduce that degenerate failure.
#
# trap_count's mean = ~ era (historic/modern split at the 2009 raw-data gap)
# was tried separately (2026-08, alongside extending the panel back to 1980)
# to address pseudo-residuals that measurably worsened once historic trap
# data went in -- reverted the same day after removing the historic-period's
# negative state anchor (see r/c_anchor_plague_state.R's "State-level
# fallback" and "Why state, not grdc_subregion" sections) left
# trap_count.mean.state1's historic intercept with zero anchored examples to
# estimate against. Confirmed live: every one of 655 historic trap_count
# rows Viterbi-decoded to state 1 had trap_count == 0 exactly (complete
# separation), and the era coefficient collapsed to the log-scale boundary
# (state1 intercept ~ -20, eramodern offset ~ +22) -- the same
# complete-separation signature CLAUDE.md documents for the earlier ae_zone
# transition blow-up, just on the observation side. trap_count's mean
# therefore has no era term (season only, see above), reintroducing the
# (bounded, previously documented) pseudo-residual miscalibration rather
# than an unbounded degenerate one -- see quarto_reports/plague_model_summary.qmd's
# Pseudo-residuals section.
#
# zinbinom (zero-inflated negative binomial) was tried for burrow_count
# (2026-08), after pseudo-residuals (hmm$pseudores()) showed a systematic
# problem -- all-positive residuals, mean 0.97, sd 0.42 across 2,983 points,
# versus the ~N(0,1) a well-fit model gives. Reverted: zinbinom hit singular
# convergence (its z zero-inflation parameter collapsed to exactly 0 for
# both states, suggesting it's redundant given size/prob's own flexibility),
# and hmmTMB doesn't implement pseudo-residuals for zinbinom at all ("not
# implemented... Returning NA"), so even a successful fit couldn't be
# checked against the diagnostic that motivated the change. On reflection,
# zero-inflation was likely the wrong diagnosis anyway: pseudo-residuals are
# qnorm(F(y)); under-predicted zero-mass would push real zero observations
# to a *small* CDF value and produce large *negative* residuals, but the
# observed pattern was the opposite (all positive) -- more consistent with
# the fitted mean being systematically too low across the board than with
# unmodelled excess zeros specifically. Worth a more targeted look before
# trying another distribution family.
#
# That more targeted look (2026-08): a live sweep of candidate additions to burrow_count's own mean
# formula (~season + log_burrow_metres_searched), since a direct fitted-vs-observed check by ae_zone
# turned up an ~18x range in the observed/fitted ratio across zones (state 1: 1.68 in SA
# Midnorth-Lower Yorke Eyre down to 0.094 in NSW Vic Slopes) -- the same NSW-vs-SA regional split
# already independently confirmed on the transition side (rain_whiplash's zone slope, soil_moisture's
# zone interaction), just showing up here as a missing geographic term on the OBSERVATION side.
# Tested (all fixed effects unless noted): +ae_zone (AIC 17719.4 -> 17588.4, best single addition),
# +grdc_subregion (AIC -> NaN, degenerate -- several subregions have only 2-6 burrow rows, the same
# thin-group problem CLAUDE.md documents for the transition side), +soil_type (AIC -> 17631.9),
# +ae_zone:season interaction (AIC -> 17581.1, worst pseudo-residual sd of anything tried). A new
# fine-scale GPP covariate (gpp_finescale, r/b_build_gpp_focal_raster.R -- native ~463m MODIS/VIIRS
# resolution with a 3x3-cell focal smooth, season-end-month grain, built 2026-08 specifically for this
# use) was added alongside these: +gpp_finescale alone (AIC -> 17706.6, the smallest AIC gain of
# anything tried but the ONLY addition that improved pseudo-residual sd below baseline, 0.425 ->
# 0.420); +ae_zone+gpp_finescale (AIC -> 17560.0, the best AIC of any variant tried).
#
# Critically, NONE of these moved the pseudo-residual MEAN closer to its 0 target -- every fixed-
# effect addition left it at 1.00-1.08 (vs baseline's already-too-high 0.964), and adding
# gpp_finescale on top of a zone term left the zone-only version's own pseudo-residual mean/sd
# completely unchanged (e.g. ae_zone alone: 1.010/0.481; ae_zone+gpp_finescale: 1.018/0.485 -- a
# real AIC gain, zero calibration gain). This consistency across six different covariate/grouping
# specifications is itself the finding: real AIC improvements from the mean formula never touch this
# specific miscalibration, reinforcing that it's a dispersion/shape problem the mean side structurally
# can't reach (see the zinbinom paragraph above), not a missing-covariate problem after all.
#
# s(ae_zone, bs = "re")/s(grdc_subregion, bs = "re") were also tried on burrow_count's mean (2026-08,
# in case partial pooling helped where fixed effects didn't) -- with an interesting REVERSAL of the
# transition side's own lesson: s(grdc_subregion, bs = "re") converges cleanly (AIC 17603.9, sane
# deviations -2.54 to 1.84) exactly where the fixed version was degenerate, confirming the thin-group
# diagnosis directly; but s(ae_zone, bs = "re") is WORSE than fixed ae_zone (AIC 17758.6 vs 17588.4) --
# ae_zone's own 8 groups already have solid counts (120-756 burrow rows each), so forcing them through
# a random effect's shrinkage costs likelihood for no stability benefit. Random effects help only
# where the group-level data is genuinely thin, not as a blanket substitute for a fixed factor.
# s(soil_type, bs = "re") was tried the same way (2026-08) and lands with ae_zone's pattern, not
# grdc_subregion's: converges cleanly (code 0, finite lambda 0.75/5.03, deviations -1.75 to 1.13 --
# no numerical blow-up at all this time), but AIC (17732.7) is worse than fixed soil_type (17631.9)
# AND worse than the no-soil_type baseline (17719.4) -- soil_type's own 6 groups already have
# reasonable counts (57-1056 burrow rows), so the same "no real pooling problem to solve, shrinkage
# just costs likelihood" explanation applies, more starkly than for ae_zone. Confirms grdc_subregion
# is the outlier requiring RE, not the norm -- across all three zone/grouping variables tried, RE only
# ever helps the one with genuinely thin per-group data.
#
# NON-LINEAR smooths on burrow_count's mean were tried next -- s(gpp_finescale, k = 3) and k = 4 --
# and both failed the same way the transition-side factor-smooths did (CLAUDE.md's "Third pass"
# paragraph): k = 4 crashed outright ("NA/NaN gradient evaluation"); k = 3 hit non-zero convergence
# with lambda exploding to ~1e47-1e48 and AIC NaN. Traced properly this time rather than just
# reverting: HMM$fit()'s own source is a SINGLE unstaged nlminb() call over every parameter jointly
# (fixed effects, transition coefficients, AND log-smoothing-parameters all at once) -- unlike mgcv's
# own gam(), which uses a dedicated GCV/REML outer loop specifically built to handle smoothing-
# parameter selection, including the common case where the optimal smoothing parameter is effectively
# infinite (the covariate wants to be linear). Confirmed live via Observation$update_lambda(): seeding
# lambda's own starting value across six points spanning 6 orders of magnitude (0.01, 1, 10, 100,
# 1000, 10000) before $fit() converges to roughly the SAME final magnitude (~1e44-1e48) almost every
# time regardless of starting point -- not a bad-starting-point artifact, but the actual profile
# likelihood surface having no finite interior optimum. Conclusion: this is BOTH a real data finding
# (gpp_finescale, like rain_whiplash and min_temp before it, genuinely has little curvature to fit --
# a linear relationship is already close to as good as it gets) AND a genuine hmmTMB package gap (a
# smoothing parameter converging toward infinity is an ordinary, common GAM outcome that a proper
# implementation handles gracefully -- report a large-but-finite lambda, fall back to effectively
# linear, done; hmmTMB's plain joint nlminb() has no such safeguard, so it walks the literal numeric
# value toward floating-point extremes instead, landing on a crash, a finite-but-marginal AIC, or NaN
# depending on exactly where the overflow happens to bite). Practical upshot: trust the LINEAR fits'
# coefficients (stable and consistent across every fixed-effect spec above); don't chase smooths
# further on any covariate in this hmmTMB build -- once a fit hits this failure mode, "genuinely
# linear" and "package artifact" are no longer distinguishable from the output alone.
#
# season/gpp_finescale confound check (2026-08): season is a coarse categorical proxy for the same
# vegetation-growth-stage signal gpp_finescale measures continuously -- confirmed live, lm(gpp_finescale
# ~ season) alone has R^2 = 0.48, so re-tested every combination with season dropped entirely
# (~log_burrow_metres_searched [+ ae_zone] [+ gpp_finescale], no ~season term) to see how much of each
# covariate's own apparent value was really just re-deriving season's. gpp_finescale's own AIC gain
# shrinks by ~6x once season is already in the model (season absent: 17856.8 -> 17784.3, -72.5; season
# present: 17719.4 -> 17706.6, -12.8 only) -- most of gpp_finescale's raw signal really is season's own
# proxy role, though a real, smaller incremental contribution survives. ae_zone's own gain is
# essentially unchanged either way (season absent: 17856.8 -> 17738.6, -118.2; season present: 17719.4
# -> 17588.4, -131.0) -- zone and season are largely independent (spatial vs temporal), unlike GPP and
# season. A second, broader finding from the same sweep: EVERY no-season variant has a better
# (lower) pseudo-residual sd than its season-matched counterpart, and pr_mean moves further from 0
# whenever season is added, in all four pairs tested -- season itself carries the same "AIC improves,
# pseudo-residual diagnostic gets worse" signature already documented above for ae_zone/grdc_subregion/
# gpp_finescale, even though season is clearly real and already adopted -- further evidence the
# miscalibration is dispersion/shape-side, not something any mean-formula covariate choice (including
# ones that are obviously worth keeping) will fix.
#
# ae_zone:season interaction was also tried in the original covariate sweep above (~season +
# log_burrow_metres_searched + ae_zone + ae_zone:season) -- AIC 17581.1 (a real gain over ae_zone alone's
# 17588.4, smaller than adding gpp_finescale instead), but pr_mean/sd (1.074/0.651) is the WORST
# pseudo-residual sd of anything tried in this entire investigation, by a wide margin (next-worst was
# 0.512) -- 7 zones x 4 seasons = 28 cells, several genuinely thin (e.g. NSW Vic Slopes' 22 Summer rows
# split further within that), reads as overfitting rather than a genuine effect. Not worth pursuing
# further given every simpler alternative already does better on calibration.
#
# A coarser version of the same interaction (2026-08) fixed that overfitting: rather than every zone
# getting its own seasonal curve, split ae_zone into just 2 groups reflecting the real summer- vs
# winter-only cropping calendar distinction (CLAUDE.md -- NSW/Qld's "summer + winter crops north" vs
# "winter-only... south of Dubbo"), and interact THAT with season instead
# (~season + log_burrow_metres_searched + ae_zone + season:summer_zone, ae_zone's own main effect
# already supplying the zone intercepts so summer_zone needs no separate main effect, just 3 extra df
# for the interaction instead of 18). Two candidate groupings tested: summer_zone = "NSW NE Qld SE"
# alone vs the other 6 zones, and "NSW NE Qld SE" + "NSW NW Qld SW" vs the other 5 -- statistically
# indistinguishable (AIC 17573.8 vs 17573.7, NW adds nothing once NE is already in, so NE alone is the
# more parsimonious choice of the two). Both BEAT the full 28-cell interaction on AIC (17573.8 vs
# 17581.1) despite far fewer parameters, AND avoid its residual blow-up entirely (pr_mean/sd 1.012/0.487,
# essentially back to ae_zone-alone's own 1.010/0.481) -- confirms the full interaction's problem really
# was overfitting individual zones' seasonal curves, not that ae_zone and season have no genuine
# interaction at all; the coarser, cropping-calendar-informed split captures the real signal cleanly.
# Stacked with gpp_finescale on top
# (~season + log_burrow_metres_searched + ae_zone + season:summer_zone_ne + gpp_finescale): AIC 17549.3
# -- the best AIC of every variant tried in this whole investigation, and confirmation the two effects
# are largely independent rather than redundant: summer_zone_ne's own marginal gain is 14.6 AIC points
# on top of ae_zone alone but only 10.7 once gpp_finescale is already present; gpp_finescale's own gain
# is 28.4 on top of ae_zone alone but only 24.5 once summer_zone_ne is already present -- a modest,
# symmetric ~4-point overlap between the two, not the near-total overlap season/gpp_finescale showed
# earlier in this same investigation. pr_mean/sd (1.012/0.485) stays flat at the same level as every
# other decent variant -- the standing calibration-side conclusion is unchanged by this addition.
#
# ADOPTED (2026-08): burrow_count's mean formula below is now ~season + log_burrow_metres_searched +
# ae_zone + season:summer_zone_ne + gpp_finescale -- the best-AIC combination found (17549.3), applied
# live (converges cleanly, transition-side coefficients confirmed materially unchanged from before this
# change -- see r/e_build_hmm_data.R for summer_zone_ne's own construction). Every other candidate
# above (grdc_subregion, soil_type, any RE or smooth variant, the full ae_zone:season interaction) was
# tested and rejected on its own merits, not left out for lack of trying. Applies to every pass (this
# function is shared by all of them), so plague_hmm_first_pass through fourth_pass all refit with this
# formula, not just the current best transition spec. The underlying pseudo-residual miscalibration
# this whole investigation started from remains UNRESOLVED -- every mean-formula change here, adopted
# or not, left it essentially unmoved (see above); next candidate direction is burrow_count's own SHAPE
# formula (currently a bare per-state constant, never given a formula), not another mean-side sweep.
#
# SHAPE formulas (2026-08, on top of the now-adopted mean formula above) -- confirmed hmmTMB supports
# a shape formula for nbinom2 at all first (smoke test, live), then tried shape ~ season (mirrors
# mean's own seasonal detection formula), shape ~ log_burrow_metres_searched (effort might affect
# variance, not just mean), shape ~ ae_zone (regional dispersion, mirroring the mean-side zone
# finding). All three converge (code 0) and all three improve AIC (season: 17549.3 -> 17500.9;
# effort: -> 17543.2; ae_zone: -> 17478.4, the best of the three) -- but EVERY ONE makes the
# pseudo-residual diagnostic WORSE, not better (pr_mean/sd 1.012/0.485 baseline -> 1.044/0.496,
# 1.021/0.498, 1.049/0.522 respectively), the opposite of the hoped-for direction and worse than any
# mean-formula change tried. shape ~ ae_zone (best AIC) also has red-flag coefficients -- NSW Vic
# Slopes state1 = 14.67, NSW NW Qld SW state2 = -20.09, boundary-like values on a log-link parameter,
# the same "formal convergence masking a degenerate fit" signature already documented elsewhere in
# this project for thin zone x state cells (e.g. Qld Central's -17.76 blow-up) -- not a trustworthy
# estimate despite the clean convergence code. NONE of the three shape formulas adopted.
#
# Combined with the mean-side sweep above, this is now ~18 formula variants across BOTH observation-
# model parameters (mean and shape) with the SAME result: real AIC gains, no pseudo-residual
# improvement, sometimes active worsening. This has stopped looking like "haven't found the right
# covariate yet" and now looks structural -- either nbinom2 itself is the wrong family for this stream
# regardless of parameterisation, or the issue is in hmmTMB's own pseudo-residual mechanism for a
# sparse, multi-stream, semi-supervised model like this one (a forward-filter-weighted mixture across
# states, not a simple per-row comparison -- see the zinbinom paragraph above), not something reachable
# from burrow_count's own formula at all. Not pursued further via burrow_count's own formula for now --
# worth checking whether trap_count/chewcard_count (which show the same unresolved miscalibration
# pattern, see above) are similarly immune to their own shape/prob formula changes before concluding
# this is systemic rather than burrow_count-specific.
#
# bait_history (whether the paddock was recently poison-baited) was tried next (2026-08) as a
# genuinely different kind of candidate for the shared pseudo-residual cause above -- unlike every
# covariate tried so far, it's a real, session-level event that would suppress trap/burrow/chewcard
# counts SIMULTANEOUSLY, independent of the true hidden state, rather than a stream-specific or
# transition-side fix. Never made it past Section A before this: build_survey_visit_grid()'s own
# final select() (r/c_build_survey_visit_grid.R) dropped it outright, so plague_state_anchors/
# hmm_data_first_pass never had it. Plumbing added (2026-08, kept): carried through
# build_survey_visit_grid() -> build_survey_state_wide()'s differs_by_stream (bait_history_traps/
# bait_history_rapid, same _traps/_rapid suffix treatment as crop_group/crop_stage) ->
# build_hmm_data() (factored, "unsure" as the explicit reference level -- the majority category, 72%
# traps/93% rapid, confirmed live -- rather than left to alphabetical accident). Confirmed live this
# is a pure addition: identical trap_count/burrow_count/chewcard_count values and row count
# (33,490) as the pre-existing hmm_data_first_pass, so every currently-adopted pass is unaffected.
#
# The raw field itself is NOT a missing-data problem -- 0% NA across every data_source, traps and
# rapid alike (confirmed live). What's actually thin is the informative category: dominated by
# "unsure" (72%/93%), with confirmed baiting ("yes") rare -- 61/3096 trap rows, 28/3845 rapid rows
# nationally.
#
# Live test (2026-08, fourth-pass transition formula held fixed, bait_history_traps/
# bait_history_rapid added to all three observation formulas' mean/prob): AIC improved substantially
# (17554.9 -> 17486.3, delta -68.7 -- the largest gain of any single observation-side addition tried
# in this whole investigation), clean convergence both fits (code 0). Pseudo-residuals barely moved,
# consistent with every other observation-side addition above (burrow_count 1.01/0.487 ->
# 1.02/0.497; chewcard_count 0.820/0.846 -> 0.803/0.780; trap_count 0.788/0.479 -> 0.833/0.568 --
# trap_count's SD is the largest single movement seen for that stream since the zone random
# intercept went in, but mean moved slightly further from 0, and it's still nowhere near the 0/1
# target).
#
# NOT adopted, parked instead -- the coefficients don't support it yet, for a reason specific to
# how thin the "yes" category is in-panel, traced live rather than assumed: bait_history_rapid has
# ZERO "yes" rows anywhere in hmm_data_first_pass. All 28 raw national "yes" rapid rows are from the
# 2026 season (Apr-Jul); tracing them through Section C, 8/28 drop at resolve_survey_visits(mode =
# "first") (an earlier visit that same paddock-season won instead -- correct behaviour, since the
# kept response counts come from that same first visit), 6/28 drop at the eastern-states filter (all
# Western Australia), and -- decisively -- every remaining row falls in Winter-2026, for which
# rain_whiplash_trough_to_peak/gpp_rolling6/soil_moisture/min_temp are ALL still NA (confirmed live)
# because the covariate rasters simply haven't caught up to the current season yet (the
# "covariates" argument's own documented trailing-edge trim, see r/e_build_hmm_data.R's header) --
# not a bait_history-specific gap, this would zero out ANY brand-new field the same way. trap_count
# has 5 real "yes" rows (thin, not zero), and shows exactly the red flag this project has learned to
# distrust even under a clean convergence code: bait_history_trapsyes is +2.77 in state 1 but -0.73
# in state 2 -- an opposite-sign flip between states off 5 rows, the same weak-identification
# signature as the reverted trap_count ~era attempt and the "Qld Central" coefficient blow-up above,
# not a trustworthy estimate.
#
# Revisit once real "yes" events accumulate in-panel -- likely within the next season or two of
# covariate-raster catch-up specifically, not indefinitely: the recording already exists (a real,
# recent, clustered uptick, not a slow trickle), it's just too new to have cleared the
# covariate-completeness filter yet.
#
# A related resolve_survey_visits() question came up during this same investigation: mode = "first"
# (r/c_resolve_survey_visits.R) is why 8 of the 28 raw "yes" rapid rows above never reach the panel
# at all -- a later visit that same paddock-season recorded "yes" but an earlier visit in the same
# season is what's kept. Options considered for using repeat within-season visits instead of just
# picking one (the three named in build_survey_visit_grid()'s own header: "ignore beyond visit 1,
# average, model as a repeat-detection dimension"): summing raw counts across visits is sound for
# chewcard_count (fresh cards each visit, genuinely independent replicate measurements -- sum
# detected count and trials together) but NOT for trap_count (number_unique_individuals_session only
# dedupes PIT-tag identity WITHIN one session, not across separate sessions -- summing two sessions'
# "unique individual" counts would double-count any recaptured animal) and murkier for burrow_count
# (burrows are stationary physical structures, so two visits along the same transect likely
# re-observe a lot of the same holes rather than sampling independently). A narrower hybrid --
# keep response variables at mode = "first" as now, but resolve bait_history itself via "any visit
# this season" instead of strictly the first visit's own value, specifically to recover cases like
# the 8 rows above -- was proposed and REJECTED (2026-08), for a reason that generalises beyond
# bait_history: baiting can genuinely happen IN BETWEEN two visits within the same nominal season,
# so "any visit recorded yes" doesn't describe the paddock's condition at either visit specifically
# -- it can attribute a later baiting event backward onto an earlier visit's own response counts,
# which is worse than the coverage gap it would fix, not just imprecise. crop_group/crop_stage carry
# the identical problem for the same reason (a paddock can genuinely be sown, or harvested, partway
# through one season -- a real change in ground conditions between visits, not a recording
# inconsistency), so this isn't specific to bait_history and wouldn't be fixed by extending the same
# "any visit" idea to those columns either. mode = "first" stays correct on these grounds, not just
# as a status-quo default: it's the one choice that keeps a visit-varying field paired with the same
# visit's own response counts, which any season-level aggregation (any/sum/average) would break.
# Not pursued; parked alongside bait_history itself, no code change made for this specific idea.
#
# ADOPTED (2026-08): every observation-side covariate is now either tied to ONE shared, freely-
# estimated coefficient across both hidden states, or deliberately left free per state -- a
# considered choice per term, not hmmTMB's own default (every covariate free per state unless
# fixpar'd, confirmed live by inspecting coeff_fe()'s own naming: every term gets independent
# ".state1."/".state2." rows unless something ties or fixes them together). The prior spec only
# applied this reasoning to the two search-effort offsets (fixed to the KNOWN constant 1, a true
# multiplicative offset); every other covariate had silently inherited hmmTMB's free-per-state
# default without anyone deciding it should be that way.
#
# The organising principle, chosen deliberately over AIC (hmmTMB's own logLik.HMM() has carried an
# "experimental for models with random effects or splines" warning on every fit since second pass --
# every adopted model has carried s(ae_zone, bs = "re") on the transition side since then, so this
# isn't a new caveat, just one that hadn't been leaned on for a modelling DECISION until now): is a
# covariate a DETECTION mechanism (how easy a real sign is to observe -- should not depend on the
# true state, since e.g. a burrow is equally hard to see under thick crop cover whether 5 mice or
# 500 are present) or a DENSITY/DISPERSION mechanism (a real, potentially state-dependent ecological
# quantity)? Tied (detection, state-invariant): season (all three streams), gpp_finescale, and
# season:summer_zone_ne (both burrow_count only) -- CLAUDE.md's own original motivation for all
# three is explicitly a ground-cover/crop-growth-stage visibility story, not a density one. Free per
# state (density/dispersion): ae_zone (burrow_count, chewcard_count) and shape (trap_count,
# burrow_count) -- ae_zone's own observation-side effect echoes the SAME NSW-vs-SA split already
# established on the transition side as a genuine regional difference in outbreak magnitude (rain_
# whiplash's zone slope, soil_moisture's zone interaction), so forcing it detection-only would assert
# something ecologically implausible; shape (overdispersion) has no detection story to begin with --
# aggregation/clustering behaviour plausibly differing between a sparse non-plague population and a
# dense, patchier plague one is a density-regime question, not a visibility one (already read this
# way elsewhere: trap_count.shape moving from 0.057/1.05 to 0.23/1.54 once the effort offset went in
# was treated as a real state-dependent dispersion difference, not noise).
#
# Mechanism: hmmTMB's fixpar argument (?hmmTMB::Observation) supports two DIFFERENT things under one
# interface -- fixing a coefficient to a literal known value (NA, what the two effort offsets use,
# confirmed already in this file), and tying two or more coefficients to ONE shared value that is
# still freely ESTIMATED (an integer/factor-level tag, TMB's own map-style device -- "estimated to a
# common value (using integers or factor levels)" per the package's own Rd docs). The tie() helper
# above assigns each distinct term its own fresh id, since sharing an id across DIFFERENT terms (e.g.
# season.L and season.Q) would force them equal to EACH OTHER too, not just tie each one across
# states within itself. Confirmed live this mechanism has no structural scope limit -- it accepted a
# tie between trap_count.mean and burrow_count.mean (same nbinom2/log-link family) without
# complaint, AND a tie between trap_count.mean (nbinom2, log link) and chewcard_count.prob (binom,
# logit link) with equally no complaint or warning -- hmmTMB does not check scale compatibility at
# all, so a cross-distribution-family tie is mechanically available but would force a literally
# incommensurate number onto two different link scales. Not pursued for that reason: a genuine
# shared-across-STREAMS effect (e.g. "season affects one underlying mouse density, which each stream
# then measures its own way") would need each stream's own link function respected, which isn't what
# a literal-value tie gives you -- that would need a real shared continuous latent-density layer
# feeding into each stream's own distribution, a materially bigger model than hmmTMB's own formula-
# based Observation API is built for. Even restricted to trap_count/burrow_count alone (same link,
# most defensible pairing), a literal tie still assumes density changes translate multiplicatively
# THE SAME WAY into trap catches and burrow counts -- a real, untested assumption, not a free
# structural improvement. Parked; worth a scoped live test (trap_count/burrow_count season only) if
# revisited, not attempted here.
#
# Confirmed live before adopting (2026-08, fourth-pass transition formula held fixed throughout):
# tying costs real AIC relative to leaving everything free (17554.9 free -> 17682.7 once season/
# gpp_finescale/season:summer_zone_ne/ae_zone were ALL tied) -- expected and accepted, per the
# organising principle above, not evidence the tying itself is wrong. A random effect on ae_zone
# INSTEAD of tying it was also tried and made things WORSE (17855.5) despite mechanically fixing the
# one degenerate cell described below -- ae_zone's own zones mostly have solid POOLED (both states
# combined) sample sizes, so forcing them through a random effect's shrinkage on top of tying costs
# likelihood for no benefit, the same lesson CLAUDE.md already documents for the free-per-state case
# repeating itself here for a related but distinct reason.
#
# A genuine data-quality finding surfaced along the way, not just a modelling choice: comparing free-
# model state1 vs state2 coefficients (as a rough guide to which terms would be expensive to tie)
# showed one wild outlier, burrow_count.mean's ae_zoneNSW NW Qld SW (state1 = 0.26, state2 = -18.9,
# nothing else came close) -- traced to textbook complete separation, not a real effect: that zone's
# own state-2 cell has exactly 12 burrow_count rows, ALL identically zero, so a log-link mean has no
# floor to stop the coefficient walking to an arbitrary boundary value (the same failure signature
# CLAUDE.md documents elsewhere for thin anchor groups). Initially over-attributed to this as "the
# single biggest driver" of the tied model's own AIC cost -- CORRECTED after actually testing it: the
# fully-tied model's own estimate for this same term comes out at a perfectly sane -1.29, because
# tying pools state1 AND state2 data together per zone (120 total rows for this one, not the thin 12-
# row state-2-only cell) -- tying solved this specific problem as a side effect, for free, so the
# real ~128-point AIC cost of tying is spread across many terms showing genuine (if more modest)
# state divergence, not concentrated in the one term that looked most dramatic in the free model.
#
# ae_zone was also tested as a new addition to chewcard_count.prob (free per state, matching
# burrow_count's own treatment) and to trap_count.mean (as a random effect, anticipating the same
# sparsity problem a raw fixed factor would hit even harder). chewcard_count: ADOPTED -- comparable
# real-observation volume to burrow_count (~2965-3019 vs 2983), coefficients came out in a plausible
# range (-1.05 to +0.6), no blow-up. trap_count: NOT adopted -- confirmed live this is a genuine data-
# volume ceiling, not a specification problem worth iterating further on. The random effect avoided
# the worst failure mode (a -18.9-style blow-up) but didn't solve anything: state 2's own lambda
# exploded to ~2.3e10 (effectively infinite), collapsing every one of its own zone deviations to ~0
# -- a more graceful failure than a boundary coefficient, but still "no usable zone effect for state
# 2," because there simply isn't the data to support one (NSW NE Qld SE: 484 state-1 rows vs 3 state-
# 2; NSW Central: 54 vs 2; SA Vic Bordertown-Wimmera: 0 rows in EITHER state -- a real, complete trap-
# survey coverage gap for that zone, the same shape of problem "Qld Central" was excluded from the
# whole panel for, CLAUDE.md, just stream-specific here). Pseudo-residuals confirm this reads as a
# real degradation, not a neutral result: trap_count's own mean moved further from 0 (0.788 -> 1.10)
# and its own |z|>2 rate nearly quadrupled (2.0% -> 7.5%). Revisit only if trap survey coverage
# genuinely improves (matches CLAUDE.md's own note that live trapping "currently only occurs at a
# handful of properties") -- not a modelling fix to keep chasing at current data volume.
#
# ADOPTED (2026-08): chewcard_count's own varying-deployment problem (10/20/40 cards depending on
# 1-4 transects) is now handled with a genuine effort-aware fix instead of the plain truncate-to-10
# approach used until now. Motivated by a conceptual question about what a chew card actually
# measures -- "occupancy" (was ANY card chewed, effort handled as trials in a detection-probability
# model) vs. "abundance" (the graded count itself is informative, effort needs proper accounting) --
# which turned out to be less of a fork than it first looked: the hidden state itself already plays
# the occupancy role (each state gets its own separate chewcard rate, low/high), so the real
# remaining choice was between the full graded count (more informative, assumes card-level
# independence within a transect) and a collapsed yes/no per paddock-season (throws away
# information, but robust to within-transect card correlation a plain binomial can't otherwise
# absorb -- a genuinely new, still-untested candidate for a piece of the shared, still-unresolved
# pseudo-residual problem, since beta-binomial, the natural fix for exactly that kind of
# extra-binomial variance, is already confirmed absent from hmmTMB, see "Distribution family
# review" above).
#
# Checked hmmTMB's own documentation before building either version (per CLAUDE.md's own
# instruction to consult the package's help pages) -- there is no separate "occupancy modelling"
# API; its case_studies/crossbill_occupancy.R is a completely standard 2-state HMM built from the
# exact same MarkovChain/Observation classes already used here, "occupancy" just naming a
# particular application (colonisation/extinction transitions = our own onset/persistence framing).
# What it DOES establish: hmmTMB's own canonical solution to a varying number of replicates (2 or 3
# surveys per site-year in the crossbill data) is multiple FIXED-size binom streams, one per
# distinct replicate count, NA elsewhere (y2 ~ binom(size=2), y3 ~ binom(size=3)) -- confirming the
# block-stream idea already parked in this project (CLAUDE.md's "genuine block-stream alternative...
# identified but parked") as the package author's own documented pattern, not a workaround.
#
# Implemented both variants live before choosing (2026-08, both on top of the adopted fourth-pass
# transition formula and the tied-across-states/free-across-states observation spec above):
#   - Block-stream count version: chewcard_count (cards 1-10) + three new streams, chewcard_block2/
#     3/4 (cards 11-20/21-30/31-40, r/a_data_rapid_session_summary.R/r/e_build_hmm_data.R), each its
#     own binom(10). Every coefficient (intercept, season, ae_zone) tied across all four blocks --
#     they represent the SAME underlying detection-rate model, just evaluated over however many
#     transects a paddock-season actually deployed, not four independent ones -- with season also
#     tied across states (matching every other stream's own treatment) and ae_zone left free across
#     states (matching burrow_count's own treatment). CONVERGED CLEANLY (code 0). Pseudo-residuals:
#     chewcard_count itself barely moved (0.801/0.847 vs. the single-stream spec's 0.816/0.836 --
#     expected, it still has far more data than the other three blocks combined and dominates the
#     shared tied estimate); chewcard_block2 (n=342): 0.892/0.985; chewcard_block3 (n=33):
#     0.679/0.857; chewcard_block4 (n=32): 0.712/0.934 -- a genuinely mixed result, not a clean win:
#     SD moved noticeably closer to the 1 target for blocks 2-4 than block 1 ever achieved (some
#     support for "more real trials data helps"), but each block's own |z|>2 rate roughly doubled
#     (6-9% vs. block 1's 4%) -- and blocks 3/4 are thin enough (32-33 rows) that those specific
#     numbers shouldn't be over-read on their own.
#   - Collapsed "any card chewed" version: a single new chewcard_any stream (binom size = 1, i.e. a
#     genuine Bernoulli trial, using ALL deployed cards not just the first 10, r/a_data_rapid_
#     session_summary.R) replacing chewcard_count entirely, same ~season + ae_zone formula. NOT
#     adopted -- failed to converge cleanly ("false convergence", code 8, with NA/NaN function
#     evaluations during optimisation), a real failure, not a borderline pass, and the same
#     signature this project has learned to distrust elsewhere (the random-slope rain_whiplash
#     attempt, the double factor-smooth blow-up). A single Bernoulli trial gives the optimiser far
#     less room than binom(10) ever did -- with only one observation's worth of information per
#     row, one ae_zone x state cell landing all-0 or all-1 reproduces the same complete-separation
#     failure burrow_count's own NSW NW Qld SW cell hit (that one needed 12 all-zero rows; a
#     Bernoulli response needs far fewer), so asking the SAME formula complexity (season + ae_zone)
#     of much thinner effective information is a genuine, informative negative result -- not
#     explored further (e.g. dropping ae_zone specifically to isolate whether that term alone is
#     what breaks it), since the block-stream version already converged cleanly and gave a usable
#     comparison.
#
# ADOPTED: the block-stream version -- it converged, it's grounded in the package's own documented
# pattern for this exact problem, and its pseudo-residual movement (whatever it ultimately means)
# is at least trustworthy, unlike a non-converged fit's own diagnostics. Whether the SD improvement
# in blocks 2-4 reflects genuine information gain from the extra card data, or is itself noise from
# small samples, is not yet resolved -- worth another look once more multi-transect surveys
# accumulate (currently ~13.5% of rows deploy more than one transect, CLAUDE.md).
#
# initial_state = "stationary" rather than hmmTMB's own default
# ("estimated", a separate initial distribution per paddock): with hundreds
# of paddocks (time series) and few anchors, letting every paddock estimate
# its own initial distribution adds a lot of free parameters relative to how
# little data constrains them -- hmmTMB's own fit-time warning recommends
# this exact change for "large number of time series".
#
# Confirmed empirically (2026-08) that fitting a single AE zone is not
# viable: anchor_plague_state()'s blanket zone-level anchoring
# (r/c_anchor_plague_state.R) means every paddock within one zone shares the
# exact same anchor timing (one flagged season per zone), so the model never
# sees an anchored example of leaving the plague state, and the fit
# degenerates to a near-absorbing plague state (transition coefficients on
# the order of +-100s on the logit scale, despite the optimiser reporting
# formal convergence -- a genuine identifiability problem, not a numerical
# bug). Pooling every eastern state together (different states/subregions are
# flagged "High" in different seasons) resolves this -- hence
# eastern_states as the caller's state_filter, not a single state.
#
# hmmTMB drops a missing stream from that row's likelihood contribution
# automatically (no imputation) -- most paddock-seasons here only have one or
# two of the three streams (trap, burrow, chewcard), so this is expected and
# desired, not a data-quality problem to fix upstream.
#
# WA ADDED (2026-09) -- hmm_states (_targets.R) becomes c(eastern_states, "WA"), matching
# gpp_focal_raster's own WA coverage at the time (since built for every paddock's state, no list). WA brings 169 paddocks across 4 AE zones (WA Central/
# Eastern/Northern/Sandplain) with real burrow_count/chewcard_count observations in every zone (no
# live-trapping, same as e.g. "SA Vic Bordertown-Wimmera" already in the fit) and 97%+ covariate
# coverage -- a substantial, usable addition, not a thin one. Directly including it under the
# previously-adopted transition spec (rain_whiplash_trough_to_peak:ae_zone, a FIXED interaction --
# every zone gets its own fully independent slope, no pooling) reproduced the exact "formal/false
# convergence with one degenerate coefficient" signature CLAUDE.md documents elsewhere (the earlier
# "Qld Central" blow-up): confirmed live, WA Sandplain's own S2>S1 (leaving-plague) zone slope
# exploded to -470 (nlminb "false convergence (8)"), everything else in a sane -4 to +1.4 range.
# Traced to a real identifiability gap, not a numerical fluke: WA Sandplain has 46 raw plague_state
# = 2 anchor rows (not zero, unlike "Qld Central") but ZERO of them are followed by a plague_state =
# 1 anchor at that same paddock's very next season -- no direct anchored evidence of ever LEAVING
# plague specifically for that zone, so a fully independent per-zone slope for that one transition
# had nothing constraining it. WA Eastern has a related but starker gap (zero plague_state = 2
# anchors of any kind) and also showed an elevated (though not exploded) S1>S2 zone-slope estimate
# (-3.76) under the same fixed-interaction spec.
#
# HIERARCHICAL ZONE SLOPE, ADOPTED (2026-09) -- following a review of Pedersen et al. (2019, PeerJ
# 7:e6876, "Hierarchical generalized additive models in ecology: an introduction with mgcv",
# relevant_papers/statistical_methods/peerj-6876.pdf) at the project owner's own direction. That
# paper's own G/GS/GI/S/I typology names the fixed rain_whiplash_trough_to_peak:ae_zone interaction
# just reverted above as "Model I" -- every group (zone) gets a fully independent slope, no pooling
# toward a shared value, so a thin group's own slope is free to wander arbitrarily far (exactly the
# WA Sandplain failure). The paper's own recommended fix for exactly this situation is "Model GS": a
# pooled/global slope plus group-level deviations pulled toward it by a SHARED penalty (mgcv's own
# `s(<group>, by = <covariate>, bs = "re")`, "a close analogue to a GLMM with varying slopes"). This
# exact spec (s(ae_zone, by = rain_whiplash_trough_to_peak, bs = "re")) was already tried once before
# in this project (2026-08, see the "third pass" paragraph above) and reverted for genuine
# instability -- "false convergence" with NaN standard errors -- diagnosed at the time as a mismatch
# between hmmTMB's own single joint nlminb() optimisation of fixed effects AND log-smoothing-
# parameters together, and mgcv's own dedicated, more robust REML/GCV outer loop for exactly this
# estimation problem (the paper's own examples all fit via `method = "REML"`, not a joint nlminb()).
# Re-tested live (2026-09) on the current, larger, WA-inclusive panel specifically because the
# motivating problem (WA Sandplain) is exactly the situation partial pooling is designed to fix, not
# assuming the 2026-08 result still holds under materially more data: CONVERGES CLEANLY this time
# (code 0, "relative convergence (4)"), no NaN standard errors, positive-definite Hessian, finite
# smoothing parameters (lambda 0.32-2.23, none of the ~1e300 explosion or exactly-1-untouched-
# starting-value collapse CLAUDE.md documents for the earlier factor-smooth attempts). Every zone's
# own slope deviation is a modest, plausible shrinkage toward the pooled estimate (-2.69 to +1.64),
# WA Sandplain and WA Eastern included -- no blow-up anywhere.
#
# This also resolves a SEPARATE, already-documented problem at the source, not just a WA one:
# "SA Vic Mallee"'s own fixed-interaction coefficient (2.344, by far the steepest of any zone under
# Model I) was the direct cause of the over-confident far-west-SA-coast risk cluster documented in
# quarto_reports/plague_model_summary.qmd's own "Known limitations" (estimated with zero supporting
# evidence at the covariate range actually driving those predictions) -- r/e_predict_plague_risk.R's
# own mask_zone_extrapolation guard only ever papered over the SYMPTOM (masking the resulting cells),
# not this cause. Under the hierarchical spec, SA Vic Mallee's own slope shrinks to the pooled
# estimate (0.487) plus its own now-modest deviation (0.288) = ~0.775 -- a real fix, not just a
# downstream mask (mask_zone_extrapolation is kept regardless, as a general safety net against any
# future zone still extrapolating past its own training range, not specifically for this case).
#
# ADOPTED for every zone, not scoped to WA alone (confirmed with the project owner) -- this
# supersedes the fixed rain_whiplash_trough_to_peak:ae_zone interaction as the transition formula's
# own zone term everywhere it's used (_targets.R's plague_hmm/plague_hmm_unsupervised), not just for
# the 4 new WA zones. r/e_predict_plague_risk.R's own zone-extrapolation-guard term-detection logic
# needed updating to match this new term's own label (see that file's header).
#
# OBSERVATION-MODEL REWORK FROM THE SECTION D EXPLORATION REPORTS (2026-09, ADOPTED Stages 1-2) -- each
# change fitted as its own variant against the rebuilt model (corrected historic QLD/ODK trap data)
# and checked for convergence, coefficient range, pseudo-residuals and decoded-state agreement:
#   Stage 1, ADOPTED: trap_count is total captures (trap success) rather than unique individuals --
#     see r/e_build_hmm_data.R's header for why. Converges cleanly; trap pseudo-residuals improve
#     slightly (mean/SD 0.39/0.67 vs 0.43/0.68).
#   Stage 2, ADOPTED: crop group, crop stage and soil type (crop_group_det/crop_stage_det/soil_type_det,
#     missing crop as "not recorded") added to the burrow and chew-card streams as detection terms
#     via detection_terms, tied across states (and across the four chew-card blocks) like season --
#     every Section D report keeps these on the mean for burrows and chew cards. AIC 36685 vs 37867
#     for Stage 1 on identical data; burrow/chew-card pseudo-residual SDs move toward 1 (burrow
#     0.47 -> 0.57, chew cards 1.32 -> 1.23) but the shared mean miscalibration remains; decoded
#     states 99.9% unchanged. Traps get no crop/soil terms: the trap report shrinks them out.
#   Stage 3, REJECTED: chew cards as zibinom (chewcard_dist = "zibinom") hit singular convergence,
#     with a coefficient stuck at 10 and implausible zero-inflation (~78% not-plague, ~36% plague).
#     Burrow zinbinom/hnbinom can't carry the effort offset (hmmTMB parameterises them by size/prob,
#     not a mean), so both streams keep their families. The burrow report's best families (PIG/
#     Sichel) aren't available in hmmTMB; the chew-card report's (beta-binomial) now is -- Stage 5.
#   Stage 5, ADOPTED: chew cards as beta-binomial (chewcard_dist = "betabinom"), the chew-card
#     report's recommended family, via a patched hmmTMB (github.com/matt-w-rees/hmmTMB, branch
#     betabinom-v2: hmmTMB 2.0.0 plus the family, pinned in renv.lock; betabinom-dev is the same
#     family on the pre-2.0.0 development version, giving the same fit). The
#     development version also corrects AIC/edf for fixpar-tied coefficients, which CRAN 1.1.2 counted
#     once per tied copy (~520 vs 355 edf here; likelihoods and estimates identical). Overdispersion
#     sigma's intercept is tied across the four blocks but free per state. Converges cleanly; AIC 27495
#     vs 36185 for Stage 2 on identical data (corrected counts). Randomised chew-card residuals become well calibrated (mean/SD 0.02 /
#     0.98, vs -0.20 / 1.52 under binom), and the posterior-predictive check now reproduces the
#     share of untouched (Pr(0) 0.77) and fully chewed (Pr(10) 0.022) cards, which binom missed
#     (simulated ~0.47 and ~0). Decoded states 99.9% unchanged; trap/burrow fit unaffected.
#   Transition revision, ADOPTED (2026-09): soil_moisture in the transitions replaced by
#     soil_moisture_anomaly (each season-end month's soil moisture as a z-score against the same month
#     in other years). Raw soil moisture's strong negative onset effect (-10 per unit) mostly tracked
#     its seasonal cycle and suppressed onset through the wet build-up to a plague, delaying the
#     warning by 2-3 seasons (2010-11 hindcast). Variant tests, scored on the pre-2013 grid hindcast
#     (r/e_hindcast_plague_occurrence.R, r/e_score_plague_hindcast.R), within-state AUC: one-year-ahead
#     onset 0.75 vs 0.57 for raw soil moisture, same-year 0.65 vs 0.69, AIC -137. Also rejected: dropping
#     soil moisture (same lead skill, +160 AIC vs the anomaly); season in the transitions, as fixed or
#     random effects, shared or by cropping region (big in-sample gains but near-degenerate fits and
#     worse hindcast skill -- it fits when the plague maps were drawn); a whiplash x soil-moisture
#     interaction (raw or anomaly: better AIC, weaker one-year-ahead skill; its exit-side effect, wet
#     soils ending plagues, is untested on its own); dropping min_temp (no valid fit).
#   Observation zones, ADOPTED (2026-09): burrow and chew-card zone effects use the adjusted AE zones
#     (ae_zone_adj, 7 in the fit; r/a_adjust_aez.R) instead of the 11 AE zones. With 11 zones several plague-state zone
#     effects had no data behind them (stuck at 0, or -16.7 for WA Sandplain burrows) and the
#     unsupervised fit ended in "false convergence" from any starting values. Merged zones with
#     separate effects per state: supervised AIC -65 vs the 11-zone model, hindcast skill unchanged
#     (one-year-ahead 0.76), and the unsupervised model fits cleanly from generic starting values, so
#     it no longer needs init. Zone effects shared by both states fitted the supervised model (-42)
#     but collapsed the unsupervised one to a single state.
#   Adjusted AE zones in the transitions, REJECTED: for both the zone intercept and the whiplash slope,
#     logLik -13,403 (vs -13,381), one-year-ahead hindcast 0.69; for the whiplash slope only, logLik
#     -13,396, one-year-ahead 0.72. The transitions keep the 11 original AE zones.
#   Trap detection terms, ADOPTED (same tests): season:summer_zone_ne and crop_group_trap_det on
#     trap_count's mean, tied across states (-62 AIC; trap-success exploration report keeps both).
#     Extra chew-card (season:summer_zone_ne, gpp_finescale) and burrow (soil_moisture) detection terms
#     gave no gain. detection_tie_groups() now matches interaction terms.
#   Transition formulas, ADOPTED (2026-09-30), from a systematic search (hypotheses per transition in
#     quarto_reports/plague_model_summary.qmd; windows screened against the state-year records; full
#     models by AE zone vs by soil group; drop-one): separate formulas for entering and leaving plague
#     (_targets.R). Entry: whiplash (zone slope) + 12-month GPP anomaly + 6-month GPP + min_temp +
#     zone intercept. Exit: whiplash x soil group + 3-month GPP anomaly + soil-moisture anomaly x soil
#     group + soil group + 3-month min-temp anomaly + min_temp + zone intercept. On the same rows:
#     AIC -201 vs the previous formula, 268 vs 372 edf, pre-2013 hindcast unchanged (one-season-ahead
#     onset 0.76). The levels (min_temp, gpp_rolling6) carry each region's breeding and crop timing:
#     dropping the exit min_temp level cost 376 AIC. The 24-month rain anomaly was dropped: its link
#     with plague starts reverses between eras (pre-2013 starts followed wetter two years, 2013+
#     drier, driven by the 2021 drought-break plague) and it cost the pre-2013 hindcast. Zone slopes
#     on exit overfit (edf ~1,460; exit smooths barely shrink); soil-group exit effects were preferred.
#     Levels are centred and scaled in the formula (the uncentred levels confounded the intercepts);
#     the supervised fit is unchanged by this. The unsupervised fit omits the exit soil-group terms,
#     which it can't identify without anchors (false convergence at every start with them).
#   Plague maps as a soft observation stream (map_stream), TESTED and NOT ADOPTED (2026-09-30): the
#     maps as a binomial(1) stream in seasons with a plague mapped in the region, hard not-plague
#     anchors kept only in seasons with none. With no hard plague anchors the survey data overrule
#     the maps: estimated Pr(mapped | not plague) = 0.24, the plague state shrinks to ~4% of
#     paddock-seasons and the pre-2013 one-season-ahead hindcast falls from 0.72 to 0.57-0.58 --
#     whether the map is used only at unsurveyed paddock-seasons or at all of them, and whether its
#     false-positive rate is estimated or fixed at 0.05/0.10. Keeping the hard plague anchors makes the
#     map stream degenerate (estimated as perfect, 0/1), i.e. back to full anchoring. The hard
#     regional anchoring stays; map_stream/map_false_positive remain available (default off).
#   Burrow soil-moisture detection, ADOPTED (2026-09-30), from the Section D burrow report (pooled
#     soil-moisture level shrunk out, soil-group-specific curves kept): soil_moisture_anomaly +
#     soil_moisture:soil_group on burrow_count's mean, tied across states. AIC -7.2 (the anomaly
#     alone: -0.2), hindcast unchanged; kept subject to plausible coefficient directions.
#   Season unordered, ADOPTED (2026-09-30): season enters the observation formulas as four separate
#     effects against Summer (treatment contrasts) rather than the ordered factor's polynomial
#     contrasts; the ties above name seasonAutumn/Winter/Spring accordingly.
#   Cropping system, ADOPTED (2026-09-30): summer_zone_ne (NSW NE Qld SE = summer cropping, from
#     the AE zone) replaced by cropping_system (sorghum / winter_cereal, each paddock's SA2 cropping
#     region, r/a_attach_cropping_system.R; winter_cereal the reference level) in the trap and burrow
#     season x cropping-system terms.
#     Earlier notes in this header refer to summer_zone_ne by its old name.
#   Model specification in _targets.R, ADOPTED (2026-10-01): every observation and transition term,
#     family, offset and state-specific term is now set in _targets.R (hmm_observation_model,
#     plague_transition_*) rather than split between there and this
#     function. Tying follows one rule (observation_fixpar()), replacing the hand-written tie() lists
#     and the detection_terms/shape_terms/obs_zone/chewcard_dist arguments, which earlier notes in this
#     header still mention. Interactions are written with their main effects (season * cropping_system,
#     soil_moisture + soil_moisture:soil_group), a reparameterisation of the earlier interaction-only
#     terms. Level covariates (whiplash, min_temp, 6-month GPP, fine-scale GPP, soil moisture) are
#     centred and scaled in the data (r/e_scale_covariates.R), replacing the hardcoded in-formula
#     scaling; centring whiplash also changes how its zone random slope is separated from the zone
#     intercepts.
#   Three states, ADDED AS A COMPARISON MODEL (2026-10-03, superseded the same day -- see the
#     production 3-state entry above): low / build-up / plague
#     (plague_hmm_3state, _targets.R), fitted with the "i>j" form of transition_model. The intended middle
#     state was a seasonal high, so seasonal peaks wouldn't drive the plague state; with plague-map anchors
#     ("3" inside mapped extents, "1,2" where not-plague is anchored now) it became a short build-up phase
#     instead -- low -> build-up (by season and cropping system) -> plague -> low, the other transitions
#     going to zero, so the adopted structure rules them out. It fits the data better than the 2-state
#     model (objective 12659 vs 13129) but its one-season-ahead hindcast skill is the same (0.720 vs 0.722),
#     so the 2-state model stays the production forecast. hmmTMB's edf/AIC are unusable for it. An
#     unsupervised 3-state fit didn't converge; its best attempt split high activity into a seasonal elevated
#     state and a non-seasonal very-high state. Prototype and tests: tmp/three_state/.
#   Three states (low / medium / plague), ADOPTED AS THE PRODUCTION MODEL (2026-10-03), replacing the
#     2-state model and its unsupervised comparison (both dropped from the pipeline). Transitions follow
#     the user's plague-formation hypotheses, each with its own formula (_targets.R, plague_transition_*):
#     low -> medium on one good year (12-month GPP, rainfall and soil-moisture anomalies, cold nights);
#     medium -> plague on long-term conditions (whiplash with a zone slope, 36-month anomalies); medium ->
#     low when recent good conditions finish (6-month soil-moisture and GPP anomalies, 6-month cold nights);
#     plague -> low with the former exit formula. Low -> plague and plague -> medium are ruled out.
#     Rainfall and soil-moisture anomalies vary by soil group (as soil moisture did on the old exit);
#     whiplash by AE zone (as on the old entry). Anchors: plague maps (plague "3", not plague "1,2"), plus
#     trap success > 20% or > 5 burrows per transect ruling out low ("2" or "2,3"), and trap success < 5%
#     from a session of >= 50 trap-nights fixing low ("1", overriding maps and burrows -- traps are trusted;
#     few burrows can mean poor visibility, so low burrow counts don't anchor). Chew cards aren't used
#     (anchors_for_states(), r/e_build_hmm_data.R). The 36-month GPP anomaly starts the panel in 1985.
#     First fit: converged (3 attempts), state shares 63/26/12% with almost no seasonal swing (the
#     2-state second state swung with the season); cold nights near zero on both transitions; sandy-earth
#     interaction coefficients large (thin data). Medium -> low compared with intercept-only in
#     tmp/three_state/run_medium_low.R: recent conditions fit far better (objective 12183 vs 12281), skill
#     no different (one-season-ahead 0.61 vs 0.65, intervals +-0.13), so kept. But both scored well below
#     the 2-state model (0.71 on the same 1985+ years), traced to medium -> plague: its three 36-month
#     anomalies all came out negative (a good three years making plague LESS likely). REVISED the same
#     day (user's choices after reviewing every term): medium -> plague gets back the transition search's
#     12-month GPP anomaly, 6-month GPP level and seasonal min temp, keeps whiplash (zone slope) and
#     36-month soil moisture, and gains cold nights (12-month, below 2 C: a screen in tmp/cold_nights/
#     found fewer cold nights preceded recorded plague years within states, AUC ~0.37 for thresholds 0-4 C,
#     but no effect on low -> medium or medium -> low, where it was dropped); rainfall anomalies dropped
#     everywhere (r = 0.83 with soil moisture over the same window, fitted with cancelling signs); the
#     soil-dependent slopes contrast cracking clay with all other soils (not_clay, r/e_build_hmm_data.R),
#     since sandy earth is nearly all WA; the 3-month min-temp anomaly dropped from plague -> low (small,
#     wrong-way). Trap success < 5% from sessions of >= 50 trap-nights now also anchors low.
#     That revision still scored 0.62 one season ahead: whiplash alone (0.73) beat the model's own
#     medium -> plague probability, as cold nights (+1.35, opposite to the state-level screen), min temp
#     and 36-month soil moisture (-3.6) fitted where and when the few mapped onsets since 2013 happened.
#     Medium -> plague variants (tmp/three_state/run_medium_low.R): whiplash only (zone slope + intercept)
#     0.76 (NSW 0.68, QLD 0.56, SA 0.87, VIC 0.84), the 2-state entry formula 0.74, against the 2-state
#     model's 0.71. ADOPTED: whiplash only (best skill; the extra terms improved the objective by just 28).
#     Cold nights, GPP and min temp no longer enter medium -> plague. Whiplash-only fits often hit
#     hmmTMB's bad starts (6 attempts for one valid fit), so plague_hmm allows 6 attempts.
#   Low -> medium on the 3-month GPP anomaly x season, ADOPTED (2026-10-05). The 12-month GPP anomaly
#     came out negative (-0.76): the medium state peaked in DROUGHT years (Pr(medium) 0.41 in 2020 vs 0.06
#     in 2022), because plague is reachable only through medium and medium -> plague is whiplash-only,
#     so the model parked paddocks in medium before the drought break, while the 12-month window still
#     read the drought. Neither the survey counts nor the map anchors support "good year -> stay low"
#     (tmp/three_state/gpp_timing.R); a counts-only (no map) model has medium following GOOD years.
#     Variants (tmp/three_state/run_medium_low.R, queue_summary.md; one-season-ahead skill, objective):
#     3-month GPP x season 0.752, 12625 (pipeline was 0.760, 12863) -- medium share 21% -> 12%, medium no
#     longer tracks drought (row-level r -0.34 -> -0.06), NSW .73 / QLD .64 up, SA/VIC .76 down, stable on
#     refit; slopes summer -1.21, autumn +0.25, winter +0.96, spring +1.15 (season = when conditions are
#     measured; build-up shows the next season). Not adopted: 3-month GPP alone 0.746 (sign positive but
#     worse fit); whiplash 0.703; recent soil moisture 0.740; x cropping system 0.704-0.740 (fit gains
#     10-30, skill falls; dual-cropping summer slope -2.95, the wrong way); + last season's 3-month GPP
#     0.746 (lag slope +0.38, fit -15) or with a season-specific lag 0.743 (fit -1 more) -- worth
#     revisiting with a longer distributed lag; a low -> plague route (fit -85, skill flat). OPEN: the
#     negative summer slope (harvest disturbance, autumn detection, or summer GPP not being mouse food?).
#   Chew cards: medium and plague share one chew rate and spread, ADOPTED (2026-10-06) via tied_states
#     (observation_fixpar()). Separately estimated, plague's chew rate came out BELOW medium's (prob
#     intercepts +0.46 vs +0.71; at real survey conditions 26% vs 31% of cards chewed): cards saturate once
#     mice build up, so they can't separate medium from plague. Tying the prob intercept cost 9 objective
#     units (skill 0.732 vs 0.752); tying prob and sigma cost 4 for 2 fewer parameters (skill 0.748, NSW .75
#     QLD .60 SA .77 VIC .76) -- adopted. Traps and burrows still separate medium from plague.
#   AE-zone random intercept on medium -> low only, tested (2026-10-07) and REVERTED: zone intercepts removed
#     from low -> medium, medium -> plague (with whiplash's zone slope) and plague -> low, and added to
#     medium -> low. Objective 12768.8 vs about 12642 with the zone terms (best of 3 fits each); one-season-
#     ahead skill 0.749 vs 0.746 overall, but QLD 0.51 vs 0.60 (SA 0.81 vs 0.76, VIC 0.83 vs 0.77). The zone
#     terms were restored as before (none on medium -> low).
#   Transition and detection respecification, ADOPTED (2026-10-07, user's design choices balancing ecological
#     expectation with earlier results): AE-zone random intercepts kept on medium -> plague only (with its
#     whiplash zone slope), dropped from low -> medium and plague -> low (dropping low -> medium's alone had cost
#     44 objective units and QLD skill 0.60 -> 0.53); low -> medium's GPP slope is one fixed slope plus
#     partially-pooled deviations per season x cropping system (s(season, cropping_system, by =
#     gpp_rolling3_anomaly, bs = "re"), one shared variance; needs cropping_system_raster for prediction).
#     Detection: burrows drop the soil-moisture anomaly; chew cards drop crop group and soil type.
#     Then (same day) soil group dropped from low -> medium (coefficients 0.00 / -0.17) and medium -> low's GPP
#     window shortened from 6 to 3 months: objective 12173.8 -> 12174.4 for 2 fewer parameters, skill 0.717 ->
#     0.719; the medium -> low GPP slope stays near zero (-0.05), so GPP was then dropped from medium -> low.
#   Low -> medium without a season main effect, ADOPTED (2026-10-07, user's design choice): seasonal
#     patterns in the counts belong to the observation model's season (x cropping system) detection terms;
#     low -> medium reflects ecological conditions, season-specific only through the 3-month GPP anomaly's
#     slope by season. With it (best of 3 fits), build-up odds at average GPP were ~9x lower from autumn
#     conditions than summer ones (season effects vs summer: autumn -2.17, winter -0.59, spring -1.22).
#   Low -> medium additions tested on the respecified model (2026-10-07/08, best of 3 fits each, against the
#     pipeline's -loglik 12113.8 / skill 0.716), NOT ADOPTED:
#     - AE-zone random intercept: -loglik ~38 better, skill 0.720, but SA's forecast medium share doubled
#       (before surveys 22% -> 45%) and only 3 of 8 attempts were valid; regional variation kept in detection.
#     - Penalised smooth of the 3-month GPP anomaly (k = 4): the penalty shrank it to the linear response
#       (curves identical, -loglik unchanged; its lower objective is an artefact of how smooths enter it), and
#       every attempt was flagged as not converged (smoothing parameter at its bound). Unpenalised (fx = TRUE)
#       smooths aren't supported by hmmTMB ("subscript out of bounds"). GPP capped at +1 fitted worse.
#       Prompted by spring surveys levelling off after very strong winters (tmp/three_state/), which the
#       likelihood doesn't support as curvature.
#     - 3-month min-temp anomaly by season: -loglik 32.6 better (AIC -22.6) but skill 0.716 -> 0.637 (QLD
#       0.54 -> 0.41, every state down), slopes opposite to the mild-winter-breeding hypothesis (winter -0.30,
#       spring -0.93): overfits particular seasons.
#     - Strong-winter overshoot (2026-10-08): after winter-cereal winters with GPP > +1, the prior Pr(medium or
#       plague) for spring was 53% while spring chew cards implied ~30% (12% / 28% / 30% implied for winter GPP
#       < 0 / 0 to +1 / > +1; the model gave 4% / 16% / 53%) -- the response is too steep. Tried: penalised GPP
#       smooths (cr k = 4, tp k = 8) collapsed to the linear response (-loglik unchanged); a per-season smooth
#       (s(gpp, by = season, k = 5)) diverged in 4 of 6 attempts and fitted worse (-loglik 12136-12142); one
#       GPP slope per season shared across cropping systems (gpp + gpp:season) cut the overshoot to 43% vs 27%
#       and raised skill to 0.725 (NSW .71 QLD .51 SA .81 VIC .78) at -loglik +20. hmmTMB's edf for these
#       random-effect/smooth terms varies implausibly between specifications (111-321), so AIC is not comparable.
#       ADOPTED (2026-10-08): the shared seasonal slopes, replacing the season x cropping-system deviations.
#     - Plague -> medium allowed (intercept only, 2026-10-08): seven of nine attempts converged to the same fit as
#       the ruled-out model (-loglik 12126.2, identical), with the plague -> medium intercept driven to about -19
#       (rejected by the +-12 coefficient check): the data rule the route out themselves, so it stays "0".
#     - Follow-ups on the strong-winter overshoot (2026-10-09), NOT ADOPTED: separate chew-card spreads for medium
#       and plague (sigma -0.14 vs +0.12, -loglik 2.2 better, check unchanged); a low -> plague route on whiplash
#       (intercept driven to ~ -22, fit identical to the ruled-out model -- with the current anchors every mapped
#       plague is reached through medium). Spring traps and burrows agree with chew cards that strong winters
#       don't raise spring activity; the rise comes 3-4 seasons later (autumn and the next winter: chewing x2-4,
#       burrows x3, mapped plague 9-12%) -- a crop-size / harvest pathway the same-season GPP term can't time.
#   Burrow detection's soil moisture and paddock-scale GPP read at the survey's own month, ADOPTED (2026-10-10,
#     a correction, not tested): they were read at the season-end month, two months after two-thirds of rapid
#     surveys (survey-month vs season-end correlation: soil moisture 0.69, paddock-scale GPP 0.30). New columns
#     soil_moisture_survey / gpp_finescale_survey (r/e_attach_survey_month_covs.R, from the monthly
#     soil_moisture_raster_coarse_nowcast and gpp_focal_raster_monthly); the transitions keep season-end values.
#     Then tested (2026-10-10), NOT ADOPTED: a drying swing on cracking clay (survey-month soil-moisture anomaly
#     minus the previous 6 months' mean) -- coefficient +0.08 (the expected sign, but negligible), -loglik 0.3
#     better, nothing else changed. With survey-month timing, burrows on cracking clay show little drying
#     effect (observed/expected 0.88-0.89 whether drier or steady); the earlier, striking wet-then-dry
#     shortfall came from season-end timing and 27 extreme cases.
#   Burrow detection: recent rainfall in place of soil moisture, ADOPTED (2026-10-10). Tested on the survey-month
#     model (best of 3 each): the previous month's rainfall anomaly by soil group -loglik 5.7 better (cracking clay
#     -0.38: an unusually wet month swells and seals clay burrows; its amount in mm fitted worse, 2.0); plus
#     consecutive dry months (< 20 mm) on cracking clay another 2.7 better (-0.27 per month: a sustained dry spell
#     cracks clay -- burrows seen 0.7 of expected after 2 dry months, 0.3 after 3+), with the clay rain slope
#     strengthening to -0.57; survey-month soil moisture then added almost nothing (clay -0.04, duplex -0.03), so
#     it was dropped. Soil order stays as the burrow intercept.
#     - Off cracking clay, recent rain or soil moisture: DROPPED (2026-10-11). The off-clay rain slope netted only
#       +0.10 (prev_rain_anomaly:not_clay). Swapping it for survey-month soil moisture level (off-clay residuals
#       had suggested -0.08 per SD) fitted +0.05 and -loglik 1.1 worse (12118.4 vs 12117.3), skill 0.725 vs
#       0.727, so recent rain and dry spells now act on cracking clay only. Sandy earth (164 burrow surveys,
#       split between WA Tenosols and NSW Kandosols) had large, unstable slopes of its own -- revisit once more WA
#       burrow surveys exist.
#     - Crop group and stage as one factor (young = seedling/vegetative, old = flowering/ripening per crop;
#       cotton merged into summer crops; stubble and sown shared across crops; bare soil and pasture their
#       own levels) on burrows and chew cards (2026-10-11), NOT ADOPTED: -loglik 9.0 worse (12127.6 vs
#       12118.6) with 5 more coefficients, skill 0.717 vs 0.724 (no state better). Thin cells gave extreme
#       values (young summer crops -3.13 on burrows, 20 surveys), and merging seedling with vegetative lost
#       a real difference. A full crop group x stage interaction wasn't fitted: residuals from the additive
#       terms showed no crop-by-stage pattern beyond summer crops (72 surveys), and many cells are near-empty.
#     - Survey timing with per-state yearly curves (2026-10-11), NOT ADOPTED: in place of each stream's season x
#       cropping system, a yearly curve per cropping system shared by all states (survey-date harmonics, tied)
#       plus each state's penalised departure from it (s(<doy>, bs = "cc", k = 8, by = cropping_system); hmmTMB
#       can't tie smooths, so a smooth is per state). -loglik 100 better (12018.3 vs 12118.6) but skill 0.728 vs
#       0.724 (NSW .73 QLD .50 SA .85 VIC .79), state certainty and Pr(plague) by season unchanged, Pr(medium)
#       in winter-cereal regions swinging slightly more by season; 12 of 18 departures shrank to zero, the
#       largest survivors in the plague state in sorghum regions (thin data); 2 valid fits in 6 attempts, about
#       an hour of computing each. Per-state smooths independently on every stream are too flexible to fit.
#     - Survey timing as a shared yearly curve, ADOPTED (2026-10-11, overnight run under the user's standing
#       rules: -loglik clearly better per added coefficient, skill no more than 0.005 worse overall or 0.03 in any
#       state, 2+ agreeing valid fits): each stream's season x cropping system replaced by cropping_system x two
#       harmonics of its own survey date (traps: trap_*, rapid surveys: rapid_*; r/e_build_hmm_data.R), tied
#       across states. Detection now changes smoothly through the year and follows each survey's actual date
#       rather than its season. -loglik 37.1 better (12081.5 vs 12118.6) for 6 more coefficients, skill 0.738 vs
#       0.724 (NSW .74 QLD .51 SA .86 VIC .80), 2 agreeing valid fits in 2 attempts. To review: mean Pr(medium)
#       in winter-cereal regions swings a little more by season (0.13-0.29 vs 0.12-0.25, summer highest).
#     - 3-month rainfall anomaly with its slope by season on low -> medium, alongside the GPP anomaly (2026-10-12,
#       overnight), NOT ADOPTED: -loglik 22.9 WORSE (12104.4 vs 12081.5) despite 4 more coefficients -- both
#       agreeing attempts landed in a poorer optimum -- with state shares shifted (69/23/9 vs 74/16/10) and
#       cancelling slopes (rain -1.15 / winter +2.72 against GPP; the 12-month soil-moisture slope flipped to
#       -1.27). Rain alongside GPP and soil moisture destabilises low -> medium, as the 12-month rain anomaly did.
#     - AE-zone departures from the 3-month GPP slope on low -> medium (s(ae_zone, by = gpp_rolling3_anomaly,
#       bs = "re"), partially pooled; 2026-10-12, overnight), NOT ADOPTED: -loglik 66.6 better (12014.9 vs
#       12081.5) for one variance (zone SD 1.07), but skill 0.693 vs 0.738 (NSW .76 QLD .52 SA .79 VIC .75). The
#       summer GPP slope turned negative (-2.23) with NSW Central and NSW Vic Slopes a further -2.02 (a good summer
#       lowering build-up there) and the 12-month soil-moisture slope flipped (-1.25); SA, Mallee and WA zones
#       leaned steeper. Zone slopes on the other low -> medium terms were therefore not tried.
#     - Burrow anchor threshold lowered from 5 to 3 per transect (2026-10-12, after a no-fit screen: at > 3, 7.7%
#       of the newly anchored seasons give low more than a 10% chance from the count alone, against none at
#       > 5), NOT ADOPTED: skill 0.735 vs 0.738 (NSW .74 QLD .51 SA .85 VIC .79), state shares and certainty
#       unchanged; more anchors for no gain, so the more conservative 5 stays.
#     - Post-plague indicator on medium -> plague, ADOPTED (2026-10-12): "post_plague" = 1 when the paddock's AE
#       zone came out of a recorded or mapped plague within the last year (r/e_build_zone_plague_history.R; on
#       the grid via r/e_build_post_plague_raster.R). Prompted by the SA Vic Mallee whiplash slope sitting at
#       ~0 although Walpeup 1983-2004 trapping (rho 0.78) and the SA/Vic yearly records (AUC 0.88) show whiplash
#       predicts Mallee plagues: every high-whiplash year without a plague came within a year of one (1999,
#       2012, 2022, 2023), and the recent ones, counted once per mapped paddock, flattened the slope. -loglik
#       91.3 better (11990.2 vs 12081.5) for one coefficient, skill 0.749 vs 0.738 (NSW .75 QLD .58 SA .84
#       VIC .80), 2 agreeing valid fits. Coefficient -10.7: in effect no plague starts in the year after a
#       zone's plague ends. The Mallee slope recovered to 1.41 (shared slope 2.51); WA Sandplain's fell to
#       ~0. The window (4 seasons) was set by looking at the same Mallee records the hindcast scores, so the
#       skill gain is partly in-sample.
#       Coefficient FIXED at -10 (2026-11-12, fixed_transition_coef in _targets.R): almost no medium -> plague
#       transitions fall in post-plague seasons, so the estimate has no finite optimum and kept drifting
#       (-10.7, then -11.8 on 2026-11-02, then ~-12.2). That left every fit formally unconverged and, once
#       past fit_plague_hmm_subprocess()'s max_hid_coef = 12, rejected: no valid fit in 9 attempts. At -10,
#       Pr(medium -> plague) is effectively 0 in a post-plague season either way, so the model's meaning is
#       unchanged; fixing it makes that rule an explicit assumption rather than an estimate.
#     - One yearly detection curve for both cropping systems (cropping_system + harmonics, no interaction;
#       2026-10-12), NOT ADOPTED: -loglik 44.3 worse (12034.5 vs 11990.2) for 12 fewer coefficients, skill
#       0.746 vs 0.749; state estimates almost unchanged (Pr(medium) correlation 0.994-0.995, most likely state
#       the same for 98.4-98.9% of surveyed paddock-seasons), but the winter-cereal summer Pr(medium) a little
#       lower (0.263 vs 0.285). The two systems' detection curves differ, without changing the states. By the
#       user's choice, traps then got one curve for both systems (a cropping-system level, no interaction): too
#       few trap sessions (972) to estimate a curve for each; burrows and chew cards keep a curve per system.
#       That final model: -loglik 12004.7, skill 0.749 (NSW .75 QLD .58 SA .84 VIC .80).
#     - One rainfall-whiplash slope for every zone on medium -> plague, the zone random intercept kept (2026-10-12),
#       NOT ADOPTED: once post_plague had restored the Mallee slope (1.41), the remaining question was whether
#       the zone slopes still earn their place. -loglik 58.6 worse (12063.3 vs 12004.7), skill 0.733 vs 0.749
#       (NSW .73 QLD .60 SA .83 VIC .80); state estimates almost unchanged (most likely state the same for
#       99.3% of surveyed paddock-seasons). The zones do respond to whiplash differently. A global plus
#       zone factor-smooth (Pedersen et al. 2019 model GS) was then tried at the user's request (2026-10-12):
#       s(whiplash, bs = "tp", k = 5) + s(whiplash, ae_zone, bs = "fs", k = 5, m = 2), replacing the linear slope,
#       zone slope and zone intercept, with post_plague kept. NO VALID FIT in 9 attempts (the first ran ~45
#       minutes, the other eight failed within ~5 minutes each), as in 2026-08. A check beforehand found no
#       curvature for it to capture: binned observed medium -> plague rates (expected transitions from the
#       forward-backward pass) tracked the fitted logit-linear curve across every whiplash decile, bar slightly
#       fewer onsets than fitted at negative whiplash. Lagged whiplash (1-4 seasons, or the 4- and 6-season peak)
#       separated onsets worse than current whiplash in every zone; WA Sandplain's onsets follow no whiplash
#       measure, so its flat slope reflects its data rather than weak pooling.
#       A by-factor smooth (model GI: s(whiplash, bs = "tp", k = 4, m = 2) + s(whiplash, by = ae_zone, bs = "tp",
#       k = 4, m = 1) + the zone intercept, post_plague kept) did fit, though only by agree_tol (two attempts
#       within 4 objective units, neither formally converged; three others failed with hmmTMB's intermittent
#       bad starts), NOT ADOPTED: -loglik 115.8 better (11888.9 vs 12004.7) but skill 0.690 vs 0.749 (NSW .79
#       QLD .55 SA .79 VIC .77). Its smoothing parameters went to almost nothing (0.0004 global, ~0.01-0.05 for
#       most zones), so most zone curves rose to a peak at whiplash ~0.8-1.0 and fell back towards zero at higher
#       whiplash -- fitting each zone's few mapped plague seasons, not a plausible response. The linear slope
#       with partially-pooled zone slopes stays.
#     - Rain after a dry spell on cracking clay: not fitted. A direct dry_months_before x prev_rain_anomaly
#       interaction is near-redundant (dry months >= 1 means last month was dry, anomaly about -0.85). Residuals
#       hinted that an above-normal month after 2+ dry months hides burrows less than the -0.56 slope implies
#       (+0.19, slope +0.31, SE 0.15), but on about 60 surveys -- revisit with more clay data.
#     - Last year's April-October GPP anomaly (crop size, gpp_growing_season_anomaly_raster's February layer) on
#       low -> medium, separate slopes for summer and autumn transitions (2026-10-09), NOT ADOPTED: -loglik 60
#       better (12066.2) but unstable (1 of 9 attempts valid; flagged attempts spread 12070-12098), skill 0.725
#       -> 0.677 (NSW .62, VIC .70), autumn slope the wrong way (summer +0.77, autumn -1.61), the winter GPP
#       slope didn't relax (+1.64) and the spring overshoot barely moved (39% vs 24% implied).
#     - Min-temp lagged one season: not fitted -- surveyed build-up was lower after mild previous seasons (e.g.
#       cards chewed after warm vs cool winters 2.4% vs 7.6%), not higher.
#     - Days below 2 C in the season (min_temp_cold_days3_raster), slopes for autumn, winter and spring (summer
#       never has one): -loglik 26.3 better, AIC -52.8, but skill 0.703 and the counts are mostly regional.
#       As a departure from each location's normal, in days (min_temp_cold_days3_departure_raster; a z-score
#       explodes for these rare counts): -loglik 40.5 better but edf +38 (AIC -4), skill 0.661. Both versions:
#       frosty springs suppress build-up (spring slope -1.5 to -1.9), colder winters slightly raise it.
#       Temperature stays on plague -> low only.
#     - Growing-season (April-October) rainfall to date (rain_growing_season_anomaly_raster, Section B), not
#       fitted: in winter-only regions it added little beyond the 3-month GPP anomaly in a check of surveyed
#       build-up (r 0.22-0.64 with GPP; summer's previous-harvest window showed no signal).
#   Chew cards: season x cropping system, ADOPTED (2026-10-07) by design rather than on diagnostics -- the chew
#     rate's seasonal detection now differs between sorghum and winter-cereal regions, matching traps and
#     burrows. Tested (best of 3 valid fits each): objective 12641.5 vs 12647.9, skill 0.751 vs 0.746 -- within
#     optimiser noise. Other chew-card detection terms tested at the same time were also within noise and not
#     adopted: paddock-scale GPP, soil moisture and its anomaly, spread by crop group.
#   Trap subregion, ADOPTED (2026-10-01): GRDC subregion on the trap mean (trap_subregion,
#     r/e_build_hmm_data.R), tied across states -- a regional / site-programme detection effect; each
#     site used one trap type, so trap type itself can't be separated from it. Coded with the main
#     sorghum (Queensland) subregion merged into the reference, since season * cropping_system already
#     carries that contrast: coded naively, both trap_subregion and ae_zone_adj duplicated it (coefficients
#     +-17). Coded this way, against the tied-zone model: subregion -26.3 AIC (~6 more edf), adjusted AE
#     zone -2.0; hindcast, Pr(plague) by zone and decoded states unchanged.
#   Observation zones tied across states, ADOPTED (2026-10-01): the burrow and chew-card ae_zone_adj
#     effects are now detection effects shared by the not-plague and plague states, replacing the
#     separate per-state zone effects above. With them separate, the plague-to-not-plague burrow
#     contrast ranged from 2.8x (SA Midnorth) to 33x (NSW Central-Slopes), letting the observation
#     model redefine the plague state by zone. Tested against the per-state model (supervised, one fit
#     per process, tmp/obs_zone_test/): tying chew cards +15.6 AIC, burrows +29.7, both +43.8 (11
#     fewer parameters); removing the zone term instead cost +114 (chew cards), +156 (burrows) and +267
#     (both). Pre-2013 hindcast unchanged (one-season-ahead 0.724 vs 0.727), Pr(plague) by zone
#     identical to three decimals, decoded states 99.9% unchanged -- with about half of paddock-seasons
#     anchored, the zone treatment changes the count fit, not where plagues are inferred.
# Fitting note: run variant fits one at a time -- several fitted at once as parallel R processes
# stopped at a NaN likelihood while still reporting "relative convergence". Separately, hmmTMB's C++ is
# intermittently non-deterministic for three-parameter chew-card families even in a fresh process, so
# the pipeline fits through fit_plague_hmm_subprocess() (r/e_fit_plague_hmm_subprocess.R), which
# retries invalid fits in a new process.
#
# PSEUDO-RESIDUAL "MISCALIBRATION" WAS LARGELY A DIAGNOSTIC ARTEFACT (2026-09): hmmTMB's own
# HMM$pseudores() evaluates the forecast CDF at the observation itself (qnorm(F(y))), with no
# randomisation -- biased for count data, where it shifts residuals up and compresses them even under a
# correct model (mean 0.47 / SD 0.70 on simulated, correctly specified nbinom2 data). The "mean well
# above 0, SD well below 1 on every stream" pattern investigated through many formula/family variants
# above is that bias. Randomised quantile residuals (r/e_randomised_pseudores.R, the plague_hmm_pseudores
# target) show trap_count (0.02 / 0.99) and burrow_count (-0.03 / 1.02) are well calibrated; only the
# chew-card streams genuinely misfit (SD ~1.5-1.7, too spread out), consistent with the posterior-
# predictive check and quarto_reports/chewcard_count_exploration.qmd (binomial can't represent chewed
# cards clustering within a session). Use randomised_pseudores(), not $pseudores(), for any future check.
#
# CITIZEN-REPORT STREAM, ADOPTED (2026-12-14): observation_model$citizen_obs fits hmm_data's citizen_obs
# column (r/e_build_hmm_data.R: MouseAlert and ODK farmer reports scored 0 = none or low, 1 = medium,
# 2 = high) as a fifth conditionally-independent stream: a beta-binomial of 2 trials, its probability and
# overdispersion estimated per state, both tied between medium and plague. The tie encodes the project
# owner's view that a high report means elevated local numbers, not a plague: a report can say "not low",
# never "plague", so plague still rests on surveys, map anchors and transitions. Paddocks known only from
# reports join the model data without map anchors (r/c_anchor_plague_state.R's decision (10)), roughly
# doubling it. Reports are less reliable than surveys, and the fit weighs them accordingly; there is no
# separate weight (hmmTMB has no per-observation weights).
#   Fitted (on the 768 reports in completed seasons, 751 of them in report-only paddocks): a report
#     is none/low, medium or high with probability 51/34/16% in the low state and 4/22/74% in medium or
#     plague -- a high report about 4.6 times likelier outside the low state, a none/low report about 13
#     times likelier in it, a medium report carrying little either way. One-season-ahead skill (pre-2013
#     era, which has no reports: they act only through the transition coefficients) 0.772 against 0.768
#     without the stream (NSW .79, QLD .65, SA .83, VIC .84) -- no change; transition coefficients moved
#     by at most 0.14. The medium state's seasonal range widened slightly (0.024 to 0.033).
#   Alternatives tested (tmp/citizen_*_test/): categorical, estimated -- skill unchanged, but a high
#     report came out likelier in the low state than in medium (the family can't keep the categories in
#     order). Categorical with fixed probabilities on surveyed paddocks only -- identical to the model
#     without it (17 reports). Binomial of 2 trials, medium and plague tied -- skill 0.775, but reports
#     became near-decisive (a high report 11 times likelier outside the low state, and a medium report
#     pointing to the low state), as report-only paddocks have nothing else to contradict them; the
#     beta-binomial's overdispersion lets reporters seeing the same state disagree.
#   Kept out on purpose: whether a report was made at all (a season without one is just missing), and a
#     media-coverage term (it tracks real plagues, so would absorb the stream's plague signal).
#   A term for ODK farmer reports against MouseAlert, with a prior centred on no difference, is worth
#     adding once a few seasons of farmer reports are in the fit (they start in Summer 2027).
#
# Later transition tests:
#   Rainfall whiplash's end point on medium -> plague, tested (2026-12-08) and REJECTED. Prompted by the
#     forecast's plague call near Ceduna: whiplash there was 2.8 (record high for those cells), but as a
#     drought breaking (30-month rainfall anomaly -2.0 in May 2025) to modestly wet (+0.8), where the same
#     score in 1993 was a swing from about normal (-0.3) to very wet (+2.6). Whiplash is the current anomaly
#     minus its lowest value in the 12-month window, so it can't tell the two apart. Variants, all on the
#     severe-only anchors, against the pipeline's one-season-ahead skill of 0.768 (NSW .79, QLD .64, SA .83,
#     VIC .83); Ceduna's chance of plague next season in brackets (pipeline 67%):
#       whiplash + the current 30-month anomaly: 0.709 (NSW .64) [82%]. The anomaly came out negative (-3.0)
#         and the whiplash slope rose from 2.5 to 4.7 -- the two terms share the end point and partly cancel,
#         leaving more weight on the trough.
#       dry depth + wet height + their interaction (each side measured from average rainfall, no zone
#         slopes): 0.688 (NSW .60, SA .74) [86%]. All positive (dry depth 2.2, wet height 0.6, interaction
#         2.1), so a whiplash-type effect in sample, carried mostly by the drought side; skill in the
#         anchored era rose to 0.94 while the pre-2013 skill fell -- overfit to the few mapped onsets.
#       whiplash only where the swing crosses average rainfall: 0.585 (NSW .47) [53%]; fixed slope -5.1
#         with the zone slopes compensating.
#       dry depth x wet height as one covariate with zone slopes: no valid fit in 9 attempts (transition
#         coefficients near 17).
#       reference, whiplash with one fixed slope and no zone slopes: 0.760 [71%] -- the zone slopes add little.
#     So the fitted evidence is that a broken drought is the signal, not how wet it ends up: the Ceduna call
#     is the model as fitted, at a whiplash value under 1% of fitted rows exceed and with no surveyed paddock
#     within 200 km. Left as it is; handled in how the forecast is presented instead. Variants in
#     tmp/whiplash_*_test/.
#
# Arguments:
#   hmm_data              build_hmm_data()'s output (r/e_build_hmm_data.R), holding every column the
#                         formulas name; its attr(, "covariate_scaling") is copied onto the fitted model
#   observation_model     the observation model, as set in _targets.R (hmm_observation_model): a named
#                         list per stream -- trap_count, burrow_count, chewcard (applied to all four
#                         chew-card blocks) and optionally citizen_obs -- each with a hmmTMB family, a vector of terms per
#                         parameter (e.g. mean = c("season", "offset(log_trap_effort)"), shape = "1"),
#                         and optionally state_specific: covariates estimated separately in each state
#                         (every other covariate is tied across states as a detection effect -- see
#                         observation_fixpar() above for the full rule), and tied_states: per parameter,
#                         states sharing one intercept (e.g. tied_states = list(prob = c(2, 3))).
#                         Supported families: nbinom2 (trap/burrow), betabinom, binom or zibinom
#                         (chew cards; size fixed at 10), betabinom (citizen_obs; size fixed at 2).
#   transition_model      two states: list(enter = <terms>, leave = <terms>), the terms for entering plague
#                         [1, 2] and leaving plague [2, 1]. More states: a named list with one element
#                         per off-diagonal transition "i>j" (from state i to j), its terms or "0" to rule
#                         it out (the last state is plague). As set in _targets.R.
#   gam_args              optional list passed to mgcv when hmmTMB builds the observation design (hmmTMB's
#                         Observation$new(gam_args = ...)), e.g. list(knots = list(month = c(0.5, 12.5))) so
#                         a cyclic smooth joins December to January. Default NULL: none.
#   init                  optional fitted HMM whose estimates are used as starting values
#                         (hmmTMB's HMM$new(init = ...)) instead of the generic ones below.
#                         Not used by the pipeline; kept for variant fits started from a previous model.
#   start_jitter          standard deviation of random noise added to the transition coefficients'
#                         starting values (default 0: none). fit_plague_hmm_subprocess() uses it on
#                         retries, so a failed attempt isn't repeated from the exact same starting
#                         point -- with init given, every retry otherwise starts identically.
#   fixed_transition_coef optional named vector of transition coefficients held at a set value instead
#                         of estimated, named as in hmmTMB's coeff_fe() (e.g. c("S2>S3.post_plague" = -10)),
#                         for a term whose estimate has no finite optimum (default NULL: none). Not
#                         jittered, and excluded from fit_plague_hmm_subprocess()'s coefficient-size check.
#   map_stream            TRUE: also fit hmm_data's plague_map column (1 inside a mapped plague
#                         extent, 0 outside, NA where not used) as a binomial(1) stream with a
#                         probability per state -- the plague maps as noisy evidence (default FALSE)
#   map_false_positive    with map_stream: Pr(inside a mapped extent | not plague) fixed at this value
#                         rather than estimated (default NULL: estimated) -- a prior belief that the
#                         maps are mostly right, since estimated freely the survey data overrule them
#
# Returns the fitted HMM object (hmmTMB::HMM, already $fit()-ed), with the model data's scaling
# constants as attr(, "covariate_scaling") (r/e_scale_covariates.R) for predictions.

fit_plague_hmm <- function(hmm_data, observation_model, transition_model, gam_args = NULL, init = NULL, start_jitter = 0, map_stream = FALSE, map_false_positive = NULL,
                           fixed_transition_coef = NULL) {

  # Transition formulas, "." on the diagonal (the reference). Two states: entering plague [1, 2] and
  # leaving plague [2, 1] (transition_model$enter / $leave). More states: one "i>j" element per
  # transition from state i to j, "0" for a ruled-out transition (intercept only, fixed very low below).
  ruled_out <- character(0)
  if (all(c("enter", "leave") %in% names(transition_model))) {
    n_states <- 2
    transition_formula <- matrix(c(".", paste_formula(transition_model$leave), paste_formula(transition_model$enter), "."), nrow = 2)
  } else {
    pairs <- lapply(strsplit(names(transition_model), ">", fixed = TRUE), as.integer)
    n_states <- max(unlist(pairs))
    transition_formula <- matrix(".", n_states, n_states)
    for (k in seq_along(pairs)) {
      terms <- transition_model[[k]]
      if (identical(terms, "0")) {
        transition_formula[pairs[[k]][1], pairs[[k]][2]] <- "~1"
        ruled_out <- c(ruled_out, paste0("S", pairs[[k]][1], ">S", pairs[[k]][2], ".(Intercept)"))
      } else {
        transition_formula[pairs[[k]][1], pairs[[k]][2]] <- paste_formula(terms)
      }
    }
    # Every off-diagonal transition must be specified.
    if (any(transition_formula[row(transition_formula) != col(transition_formula)] == ".")) {
      stop("fit_plague_hmm(): every off-diagonal transition \"i>j\" needs terms, or \"0\" to rule it out.")
    }
  }
  hid <- hmmTMB::MarkovChain$new(
    data          = hmm_data,
    n_states      = n_states,
    formula       = transition_formula,
    initial_state = "stationary"
  )
  # Ruled-out transitions fixed at a logit-scale intercept of -15 (probability about 3e-7).
  fixed_hid <- stats::setNames(rep(-15, length(ruled_out)), ruled_out)
  # Plus any transition coefficients held at a set value (fixed_transition_coef).
  if (length(fixed_transition_coef) > 0) {
    # Each name must match a coefficient in the transition formulas, or the fix would silently do nothing.
    unknown <- setdiff(names(fixed_transition_coef), rownames(hid$coeff_fe()))
    if (length(unknown) > 0) {
      stop("fit_plague_hmm(): fixed_transition_coef names not in the transition model: ", paste(unknown, collapse = ", "))
    }
    fixed_hid <- c(fixed_hid, fixed_transition_coef)
  }
  # One fixpar call for all of them (NA: not estimated), then seed each at its value.
  if (length(fixed_hid) > 0) {
    hid$update_fixpar(list(hid = stats::setNames(rep(NA, length(fixed_hid)), names(fixed_hid))))
    hid_coeff <- hid$coeff_fe()
    hid_coeff[names(fixed_hid), 1] <- fixed_hid
    hid$update_coeff_fe(hid_coeff[, 1])
  }

  # The hmmTMB streams behind each specification name: the chew-card specification applies to all four
  # chew-card blocks (cards 1-10, 11-20, 21-30, 31-40 -- r/e_build_hmm_data.R), hmmTMB's documented
  # pattern for a varying number of fixed-size binomial replicates.
  chewcard_streams <- c("chewcard_count", "chewcard_block2", "chewcard_block3", "chewcard_block4")
  stream_key <- c(trap_count = "trap_count", burrow_count = "burrow_count",
                  stats::setNames(rep("chewcard", length(chewcard_streams)), chewcard_streams),
                  citizen_obs = "citizen_obs",
                  plague_map = "plague_map")
  streams <- names(stream_key)[stream_key %in% names(observation_model)]

  # Each stream's family and formulas (one per parameter: every list element except "family",
  # "state_specific" and "tied_states").
  param_names <- function(spec) setdiff(names(spec), c("family", "state_specific", "tied_states"))
  dists <- lapply(streams, function(s) observation_model[[stream_key[[s]]]]$family)
  # Single-state terms (hmmTMB's state1(), state2(), ...) are written first: hmmTMB's make_formulas()
  # finds them by their position among the formula's variables but uses that position among its term
  # labels, which only line up when they come first -- placed after an interaction, the wrong term is
  # moved between states (found 2026-10-03; checked after building the observation model below).
  state_term <- function(terms) grepl("^state[0-9]+\\(", terms)
  formulas <- lapply(streams, function(s) {
    spec <- observation_model[[stream_key[[s]]]]
    lapply(spec[param_names(spec)], function(terms) stats::as.formula(paste_formula(c(terms[state_term(terms)], terms[!state_term(terms)]))))
  })
  names(dists) <- names(formulas) <- streams
  # Every offset(<covariate>) term across the specification, fixed at 1 below.
  offset_terms <- unique(unlist(lapply(observation_model, function(spec) lapply(spec[param_names(spec)], offset_variables))))
  # Each stream's state-specific covariates (none if not given).
  state_specific_terms <- lapply(observation_model, function(spec) spec$state_specific)
  # Each stream's tied states (none if not given): states sharing that parameter's intercept.
  tied_states <- lapply(observation_model, function(spec) spec$tied_states)

  # Fail before fitting if a stream's terms are exactly redundant on the rows that stream observes (e.g.
  # soil_group alongside soil_type_det, which nests it, or a factor level with no observations): those
  # coefficients can't be estimated. The four chew-card blocks are checked together, since their
  # coefficients are tied. Near-duplicates (two terms differing on a handful of rows) pass this check,
  # but are caught after fitting by fit_plague_hmm_subprocess()'s coefficient-size check.
  for (k in intersect(names(observation_model), stream_key)) {
    spec_streams <- names(stream_key)[stream_key == k]
    observed <- Reduce(`|`, lapply(spec_streams, function(s) !is.na(hmm_data[[s]])))
    for (param in names(formulas[[spec_streams[1]]])) {
      # Only the ordinary (parametric) terms: smooths and random effects (s(), te(), ti()) are penalised,
      # so they can't make the fit unidentifiable the same way, and model.matrix() can't build them --
      # nor hmmTMB's single-state terms (state1(), state2(), ...).
      labels <- attr(stats::terms(formulas[[spec_streams[1]]][[param]]), "term.labels")
      parametric <- labels[!grepl("^(s|te|ti|state[0-9]+)\\(", labels)]
      if (length(parametric) == 0) next
      parametric_formula <- stats::as.formula(paste("~", paste(parametric, collapse = " + ")))
      X <- stats::model.matrix(parametric_formula, hmm_data[observed, , drop = FALSE])
      qr_X <- qr(X)
      if (qr_X$rank < ncol(X)) {
        stop("fit_plague_hmm(): ", k, " ", param, " terms can't all be estimated from its observations -- redundant column(s): ",
             paste(colnames(X)[qr_X$pivot[(qr_X$rank + 1):ncol(X)]], collapse = ", "))
      }
    }
  }

  # Starting values, ordered from the lowest state to plague (two states: not-plague, plague; three: low,
  # build-up, plague), with shape = 1 (moderate overdispersion) for the two count streams. These only
  # seed the optimiser. Chew-card size (10 cards per block) is fixed; it needs a per-state vector, since
  # a scalar silently mis-broadcasts.
  start_means <- list(`2` = list(trap = c(8, 30), burrow = c(0.5, 8), chew = c(0.05, 0.4)),
                      `3` = list(trap = c(4, 12, 30), burrow = c(0.2, 1.5, 8), chew = c(0.03, 0.12, 0.4)))[[as.character(n_states)]]
  if (is.null(start_means)) stop("fit_plague_hmm(): starting values are only defined for 2 or 3 states.")
  per_state <- function(value) rep(value, n_states)
  count_par <- list(trap_count = list(mean = start_means$trap, shape = per_state(1)),
                    burrow_count = list(mean = start_means$burrow, shape = per_state(1)))
  for (s in names(count_par)) {
    if (s %in% names(observation_model) && observation_model[[s]]$family != "nbinom2") {
      stop("fit_plague_hmm(): starting values are only defined for ", s, " as nbinom2.")
    }
  }
  # zibinom adds a zero-inflation probability z, betabinom an overdispersion sigma.
  chewcard_par <- switch(observation_model$chewcard$family,
    zibinom   = list(size = per_state(10), prob = start_means$chew, z = per_state(0.1)),
    betabinom = list(size = per_state(10), prob = start_means$chew, sigma = per_state(0.5)),
    binom     = list(size = per_state(10), prob = start_means$chew),
    stop("fit_plague_hmm(): unsupported chew-card family ", observation_model$chewcard$family))
  par <- c(count_par[intersect(names(count_par), streams)],
           stats::setNames(rep(list(chewcard_par), length(chewcard_streams)), chewcard_streams))

  # Optional citizen-report stream (see the header): the report score as a beta-binomial of 2 trials.
  if ("citizen_obs" %in% streams) {
    if (observation_model$citizen_obs$family != "betabinom" || !setequal(param_names(observation_model$citizen_obs), c("prob", "sigma"))) {
      stop("fit_plague_hmm(): citizen_obs must be family \"betabinom\" with parameters prob and sigma (a report score of 2 trials).")
    }
    # Two trials in every state (fixed by the family); a report probability starting low in the low state
    # and higher in the others, with moderate overdispersion.
    par$citizen_obs <- list(size = per_state(2), prob = c(0.3, rep(0.55, n_states - 1)), sigma = per_state(0.5))
  }

  # Optional plague-map stream (map_stream = TRUE): hmm_data's plague_map column, 1 inside a mapped
  # plague extent and 0 outside (NA where not used), as a binomial(1) observation whose probability
  # is estimated in each state -- the maps as noisy evidence rather than fixed states.
  if (map_stream) {
    dists$plague_map    <- "binom"
    formulas$plague_map <- list(prob = ~1)
    par$plague_map      <- list(size = c(1, 1), prob = c(0.05, 0.6))
  }

  obs <- hmmTMB::Observation$new(data = hmm_data, dists = dists, formulas = formulas, par = par, n_states = n_states, gam_args = gam_args)

  # Check every state's formula holds exactly the intended terms: all ordinary terms, plus only its own
  # single-state terms (state1(x) in state 1 only, and so on). Guards against the make_formulas()
  # misallocation described above.
  # Each term label with its interaction variables sorted (R orders them by first appearance in the formula, which can differ
  # between the specification and the formula hmmTMB builds), smooth terms left as they are.
  term_set <- function(f) {
    labels <- gsub(" ", "", attr(stats::terms(f), "term.labels"))
    sort(vapply(labels, function(l) if (startsWith(l, "s(")) l else paste(sort(strsplit(l, ":", fixed = TRUE)[[1]]), collapse = ":"), character(1), USE.NAMES = FALSE))
  }
  for (s in streams) {
    spec <- observation_model[[stream_key[[s]]]]
    for (param in param_names(spec)) {
      terms_vec <- sub("^offset\\((.*)\\)$", "\\1", spec[[param]])
      ordinary <- setdiff(terms_vec[!state_term(terms_vec)], "1")
      for (k in seq_len(n_states)) {
        own <- sub(paste0("^state", k, "\\((.*)\\)$"), "\\1", terms_vec[grepl(paste0("^state", k, "\\("), terms_vec)])
        # Parsed the same way as the built formula, so quoting and spacing compare equal.
        intended <- c(ordinary, own)
        expected <- if (length(intended) == 0) character(0) else term_set(stats::as.formula(paste("~", paste(intended, collapse = " + "))))
        built <- term_set(obs$formulas()[[s]][[param]][[paste0("state", k)]])
        if (!identical(built, expected)) {
          stop("fit_plague_hmm(): ", s, " ", param, " state ", k, " formula doesn't match the specification -- built: ",
               paste(setdiff(built, expected), collapse = ", "), " extra; ", paste(setdiff(expected, built), collapse = ", "), " missing.")
        }
      }
    }
  }

  # Which coefficients are fixed, tied across states/blocks, or free -- one rule, see
  # observation_fixpar() above.
  # (obs$dists()'s fixed() flags which parameters each family holds fixed, e.g. binomial size.)
  fixed_params <- lapply(obs$dists(), function(d) names(which(d$fixed())))
  fixpar_obs <- observation_fixpar(rownames(obs$coeff_fe()), hmm_data, stream_key, state_specific_terms, offset_terms, fixed_params, tied_states)

  # Map stream's false-positive rate fixed (map_false_positive), seeded to its value below.
  if (map_stream && !is.null(map_false_positive)) {
    fixpar_obs <- c(fixpar_obs, "plague_map.prob.state1.(Intercept)" = NA)
  }

  obs$update_fixpar(list(obs = fixpar_obs))

  # Seed the offset coefficients to exactly 1 -- fixpar above only fixes them at whatever value they
  # currently hold, so this has to run after update_fixpar() (which seeds every non-par= covariate
  # coefficient to 0) but before $fit().
  coeff_fe <- obs$coeff_fe()
  offset_rows <- rownames(coeff_fe)[sub("^[^.]+\\.[^.]+\\.state[0-9]+\\.", "", rownames(coeff_fe)) %in% offset_terms]
  coeff_fe[offset_rows, 1] <- 1
  if (map_stream && !is.null(map_false_positive)) {
    coeff_fe["plague_map.prob.state1.(Intercept)", 1] <- stats::qlogis(map_false_positive)
  }
  obs$update_coeff_fe(coeff_fe[, 1])

  # Starting values from a previous fit when init is given (see the init argument above).
  hmm <- if (is.null(init)) hmmTMB::HMM$new(obs = obs, hid = hid) else hmmTMB::HMM$new(obs = obs, hid = hid, init = init)
  # Optional jitter on the free transition coefficients' starting values (see the start_jitter argument);
  # ruled-out transitions and fixed_transition_coef stay at their set values.
  if (start_jitter > 0) {
    hid_coeff <- hmm$hid()$coeff_fe()
    free <- !(rownames(hid_coeff) %in% names(fixed_hid))
    hid_coeff[free, 1] <- hid_coeff[free, 1] + stats::rnorm(sum(free), 0, start_jitter)
    hmm$hid()$update_coeff_fe(hid_coeff[, 1])
  }
  hmm$fit(silent = TRUE)

  # The model data's scaling constants travel with the model, so predictions scale new data the same way.
  attr(hmm, "covariate_scaling") <- attr(hmm_data, "covariate_scaling")
  hmm
}
