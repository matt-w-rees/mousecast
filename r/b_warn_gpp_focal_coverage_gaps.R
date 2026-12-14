# Flag any paddock whose gpp_finescale value (build_gpp_focal_raster(),
# r/b_build_gpp_focal_raster.R) is NA in EVERY season -- i.e. its whole focal
# window has no valid land data in any month, so compute_focal_raster()'s own
# na.policy = "all" has nothing left to recover. A paddock NA in only SOME
# seasons is not flagged -- that's ordinary missingness (e.g. seasons before
# GPP begins), not this structural coastal-masking gap. Kept as its own
# pipeline step, so this keeps getting checked as new paddocks are added.
#
# Reads the values already attached in paddock_season_covs -- each paddock's
# own centroid value, exactly what the models use, for exactly the paddocks
# with observations -- rather than overlaying every loaded paddock polygon on
# the raster again, which took about 8 minutes every time a paddock was added.
#
# message(), not warning() -- a console-only note, not a pipeline-level
# data-quality warning surfaced via tar_meta().
#
# Arguments:
#   paddock_season_covs  one row per paddock x season, with paddock_id and
#                        gpp_finescale
#
# Returns (invisibly) a vector of flagged paddock_id values (empty if none)
# -- also prints a message() naming them and describing the consequence, when
# any are found.

warn_gpp_focal_coverage_gaps <- function(paddock_season_covs) {

  # Paddocks with no gpp_finescale value in any season.
  has_value <- unique(paddock_season_covs$paddock_id[!is.na(paddock_season_covs$gpp_finescale)])
  flagged   <- setdiff(unique(paddock_season_covs$paddock_id), has_value)

  if (length(flagged) > 0) {
    message(
      "warn_gpp_focal_coverage_gaps(): gpp_finescale is NA in every season for ", length(flagged),
      " paddock(s) -- no valid land pixel anywhere in their own focal window, so gpp_finescale can't be ",
      "used for any observation from these paddocks, in either of its own consumers (Section E's ",
      "burrow_count detection formula, Section D's chewcard_count_exploration.qmd) (paddock_id: ",
      paste(flagged, collapse = ", "), ")"
    )
  }

  invisible(flagged)
}
