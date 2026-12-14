# The "Season-year_adj" labels as one ordered factor in chronological order (the same convention as
# build_monthly_rows.R), with levels spanning every season present in x.
#
# Arguments:
#   x   character vector of "Season-year_adj" labels (e.g. "Winter-2021")
#
# Returns x as an ordered factor.

order_season_year_adj <- function(x) {
  season_rank <- c(Summer = 1L, Autumn = 2L, Winter = 3L, Spring = 4L)
  season_chr  <- sub("-.*", "", x)
  year_adj    <- as.integer(sub(".*-", "", x))
  factor(x, levels = unique(x[order(year_adj, season_rank[season_chr])]), ordered = TRUE)
}

# Add the citizen-observation stream (MouseAlert and ODK farmer reports) to the wide panel: one more
# set of stream columns per paddock x season, and extra rows for paddocks (or seasons) that only the
# citizen data covers.
#
# Collapsed first to one report per paddock x season (resolve_survey_visits(mode = "first"), as for
# the survey streams). The stream's own columns get an "_obs" suffix where the survey streams have a
# same-named field (visit, survey_date, crop_stage, bait_history, obs_weight); mouse_abundance and
# observation_id keep their names, and data_source becomes observation_source. Covariates and static
# paddock attributes are shared with the panel and coalesced into one copy.
#
# Arguments:
#   data                             the wide panel so far (traps + rapid), season_year_adj as character
#   survey_model_data_observations   build_survey_model_data(survey_type = "observations")'s output
#
# Returns data with the observation columns added and season_year_adj still character.

join_observation_stream <- function(data, survey_model_data_observations) {
  join_keys <- c("paddock_id", "season_year_adj")

  obs <- resolve_survey_visits(survey_model_data_observations, survey_type = "observations", mode = "first") |>
    # Citizen observations record no crop group (an all-NA placeholder from build_survey_visit_grid()).
    dplyr::select(-crop_group) |>
    # Fields the survey streams also have, kept separate per stream.
    dplyr::rename_with(~ paste0(.x, "_obs"), dplyr::all_of(c("visit", "survey_date", "crop_stage", "bait_history", "obs_weight"))) |>
    # Which citizen source the report came from (mouse_alert or odk_farmer_observations).
    dplyr::rename(observation_source = data_source) |>
    # Character key, as on the panel side (two ordered factors with different level sets can't be joined).
    dplyr::mutate(season_year_adj = as.character(season_year_adj))

  # Covariates and static attributes present on both sides.
  shared_cols <- setdiff(intersect(names(data), names(obs)), join_keys)
  data <- dplyr::full_join(data, obs, by = join_keys, suffix = c("", ".obs"))

  # One copy of each shared column: the panel's value, or the observation side's where the panel had no row.
  for (col in shared_cols) {
    data[[col]] <- dplyr::coalesce(data[[col]], data[[paste0(col, ".obs")]])
    data[[paste0(col, ".obs")]] <- NULL
  }
  data
}

# Merge the two survey types' seasonal panels (r/c_build_survey_model_data.R)
# into one wide row per paddock x season, with separate response/effort
# columns per stream (traps, burrows, chewcards) -- the shape hmmTMB's
# multi-stream observations need (r/e_build_hmm_data.R), and also a useful
# general-purpose "everything about this paddock-season" table on its own.
#
# Each input is first collapsed to at most one row per paddock x season via
# resolve_survey_visits(mode = "first") (r/c_resolve_survey_visits.R) -- the
# HMM this feeds operates at one row per site x seasonal timestep, not per
# individual visit.
#
# Columns shared by both inputs fall into two groups:
#   - covariates and static paddock attributes (ae_zone, soil_type, state,
#     longitude, latitude, year_adj, season, and every rain/GPP/soil-moisture
#     column, current + lag1) -- identical on both sides, since both tables
#     were joined from the same paddock_season_covs_lagged /
#     paddocks_sf_with_soil_type (r/c_build_survey_model_data.R). Coalesced
#     down to one copy each rather than duplicated.
#   - columns that legitimately differ per stream even though both tables
#     have them -- survey_date/crop_group/crop_stage/bait_history (traps and
#     rapid visits happen on different dates, so each can carry its own
#     value), obs_weight (a stream-level constant). These get an explicit
#     _traps/_rapid suffix instead.
#
# Adds result_traps/result_burrow: outcome per unit effort, same definition
# as surveys_all's own result_traps/result_burrow (r/a_combine_survey_data.R),
# recomputed here at this table's paddock x season grain -- used by
# calibrate_plague_threshold()/anchor_plague_state() (r/c_calibrate_plague_threshold.R,
# r/c_anchor_plague_state.R), but also a generally useful density metric on
# its own.
#
# survey_model_data_observations (optional) adds the citizen-observation
# stream (MouseAlert and ODK farmer reports) the same way -- see
# join_observation_stream() above. NULL (default) leaves it out.
#
# Returns one row per paddock x season_year_adj (the union of paddock-seasons
# across the survey types given), NA in a stream's own columns wherever that
# paddock-season wasn't surveyed by that method.

build_survey_state_wide <- function(survey_model_data_traps, survey_model_data_rapid, survey_model_data_observations = NULL) {

  traps <- resolve_survey_visits(survey_model_data_traps, survey_type = "traps", mode = "first")
  rapid <- resolve_survey_visits(survey_model_data_rapid, survey_type = "rapid", mode = "first")

  join_keys         <- c("paddock_id", "season_year_adj")
  differs_by_stream  <- c("visit", "survey_date", "crop_group", "crop_stage", "bait_history", "obs_weight")
  shared_cols        <- setdiff(intersect(names(traps), names(rapid)), c(join_keys, differs_by_stream))

  # season_year_adj is an ordered factor built independently on each side (build_monthly_rows.R),
  # so its own level SET differs whenever the two survey types cover different year ranges (traps
  # now starts 1980, rapid still starts 2009, 2026-08) -- dplyr::full_join() refuses to match two
  # factors with different levels, same reason build_survey_model_data() already casts to character
  # before its own join. Cast here too, then rebuild as one proper ordered factor afterward (same
  # "Season-year_adj", chronological-order convention as build_monthly_rows.R) spanning the union
  # of both inputs' own years, not just whichever side happened to be joined first.
  traps <- dplyr::mutate(traps, season_year_adj = as.character(season_year_adj))
  rapid <- dplyr::mutate(rapid, season_year_adj = as.character(season_year_adj))

  data <- dplyr::full_join(traps, rapid, by = join_keys, suffix = c("_traps", "_rapid"))

  # Coalesce each shared covariate/static column's _traps/_rapid pair back to
  # one column -- identical wherever both sides are non-NA, whichever side is
  # present when only one stream surveyed that paddock-season.
  for (col in shared_cols) {
    data[[col]] <- dplyr::coalesce(data[[paste0(col, "_traps")]], data[[paste0(col, "_rapid")]])
    data[[paste0(col, "_traps")]] <- NULL
    data[[paste0(col, "_rapid")]] <- NULL
  }

  # Citizen observations as a third stream, if given.
  if (!is.null(survey_model_data_observations)) data <- join_observation_stream(data, survey_model_data_observations)

  # Back to one ordered factor spanning every stream's seasons.
  data$season_year_adj <- order_season_year_adj(data$season_year_adj)

  data |>
    dplyr::mutate(
      result_traps = dplyr::if_else(
        !is.na(number_functional_traps_session) & number_functional_traps_session > 0,
        round(number_unique_individuals_session / number_functional_traps_session, 3), NA_real_
      ),
      result_burrow = dplyr::if_else(
        !is.na(burrow_transects_surveyed) & burrow_transects_surveyed > 0,
        round(burrow_total_count / burrow_transects_surveyed, 2), NA_real_
      )
    )
}
