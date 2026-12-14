# Add a semi-supervised HMM state anchor to the paddock x season panel
# (r/c_build_survey_state_wide.R), from recent_plague_maps (r/c_read_recent_plague_maps.R's
# hand-digitised, paddock-scale plague-extent polygons) -- REPLACES (2026-09) the previous
# state x year / state x season (a)+(b) rule, which is kept, not deleted, in
# r_not_in_use/c_anchor_plague_state.R (see that file's own header for the full history of what
# was tried before this and why).
#
# Arguments:
#   survey_state_wide  r/c_build_survey_state_wide.R's output -- one row per paddock x
#                       season_year_adj, with its own longitude/latitude/season/year_adj columns
#   recent_plague_maps r/c_read_recent_plague_maps.R's output -- one polygon feature per reported
#                       area of mouse activity, keyed by season/year
#   census_start       "<Season> <YYYY>" (year_adj convention) -- first season the maps are read
#                       as a complete census of plague activity, see decision (3) below
#   lookback_seasons   seasons before each plague anchor that are un-anchored, see "BACKWARD
#                       un-anchoring" below
#   map_season_absence TRUE (default): not-plague anchors only in seasons with no plague mapped
#                       anywhere, see decision (4) below
#   map_season_scope   "national" (default): a plague mapped anywhere releases every paddock's
#                       not-plague anchor that season; "region": only paddocks in the same region
#                       as the mapped plague -- WA or the eastern states (west/east of 129 E)
#   drop_summer_maps   TRUE: no plague anchors from Summer maps, see decision (6) below
#   drop_map_seasons   character vector of "<Season> <YYYY> <STATE>" (e.g. "Spring 2021 NSW") or
#                       "<Season> <YYYY> <GRDC subregion>" (e.g. "Winter 2026 Kwinana West"):
#                       mapped plague seasons whose plague anchors are dropped in that state or
#                       subregion, see decisions (7) and (9) below
#   plague_severities  severities whose mapped extents give plague anchors (e.g. "severe"); NULL
#                       (default) keeps every severity, see decision (8) below
#   anchor_paddock_ids optional paddock IDs that can carry map anchors (e.g. paddocks with structured
#                       surveys); every other paddock stays unanchored, see decision (10) below. NULL
#                       (default) anchors every paddock
#
# Rule, decided directly with the project owner (2026-09) rather than re-derived from first
# principles (unlike the (a)+(b) rule's own iterative history) -- see chat for the 3 explicit calls
# made:
#   1) FULL REPLACEMENT, not layered alongside the old (a)+(b) rule -- plague_state = 2 anchors
#      come only from recent_plague_maps' own polygons, and every season before census_start is
#      completely unanchored (plague_state = NA; see decision (3) for the window itself). Not yet
#      re-validated the way every step of the old rule's own history was (convergence, coefficient
#      plausibility, pseudo-residuals, per CLAUDE.md) -- treat plague_hmm's next live re-fit under
#      this rule as the first real check, not this function's own correctness.
#   2) ALL THREE severities (minor/moderate/severe) count as plague evidence for a paddock inside a
#      mapped polygon -- not just moderate+severe or severe-only. Superseded by decision (8).
#   3) CENSUS WINDOW (revised 2026-09 with the project owner): every paddock-season from
#      census_start (default Summer 2013) up to the latest season recent_plague_maps covers anchors
#      to plague_state = 1 (non-plague) unless it falls inside a polygon mapped for that exact
#      season -- WHETHER OR NOT that season has a map/folder at all. The maps are read as a
#      complete record of every plague from census_start onward: a season with no map means no
#      plague was reported anywhere, not that nobody looked. (Originally, 2026-09, only seasons WITH
#      a map got plague_state = 1 and unmapped seasons stayed NA -- that left e.g. 2019 and
#      2022-2025 fully unanchored.) Before census_start everything stays NA: the maps don't reach
#      back that far, and yearly_plague_occurrence.csv flags real plagues there (e.g. 2010/2011 in
#      every eastern state) that a blanket plague_state = 1 would directly contradict. After the
#      latest mapped season everything also stays NA, since a season not yet mapped (or not yet
#      happened -- the panel runs past the current date) isn't evidence of no plague.
#   4) MAP-SEASON ABSENCE (2026-09-30, decided with the project owner): in a season with a plague
#      mapped ANYWHERE in Australia, only the plague_state = 2 anchors inside the mapped extents are
#      kept; every other paddock that season is left unanchored (NA), for the model to estimate,
#      since hand-drawn extents are least reliable about absence while a plague is under way
#      (edges, unmapped smaller outbreaks). Seasons with no plague mapped anywhere keep their
#      plague_state = 1 anchors. Tested against full absence anchoring on the adopted transition
#      formula: the plague state grew only slightly (6.1% to 7.5% of paddock-seasons, Viterbi) and
#      the pre-2013 hindcast was similar (same-season onset AUC 0.69 vs 0.63, one-season-ahead
#      0.72 vs 0.76, occupancy 0.68 vs 0.67). Dropping absence anchors altogether let the plague
#      state take over (88%), and keeping them only where surveyed wasn't enough either (47%) --
#      absence anchors on unsurveyed paddocks are what hold "plague" to its mapped meaning.
#      map_season_absence = FALSE restores decision (3) alone.
#   5) REGIONAL SCOPE (2026-09-30, decided with the project owner): with map_season_scope = "region"
#      (as _targets.R uses), decision (4) applies within each region separately -- WA or the eastern
#      states, split at 129 E -- so a plague mapped only in WA keeps the eastern states' not-plague
#      anchors that season, and vice versa, since the two cropping systems are separate. Against the
#      national scope: pre-2013 hindcast one-season-ahead onset 0.73 vs 0.72, same-season onset 0.61
#      vs 0.69, occupancy 0.67 vs 0.68 (all within the year-resampled intervals); chosen on principle.
#
#   6) SUMMER MAPS NOT ANCHORED (2026-10-07, decided with the project owner): Summer extents are
#      inferred from the seasons either side rather than observed, so paddocks inside them are left
#      unanchored (NA) instead of plague. The Summer polygons still count as "a plague mapped this
#      season" for decision (4), so paddocks outside them stay unanchored too, as before.
#   7) DROPPED MAP SEASONS (2026-10-07, decided with the project owner after comparing the maps
#      against the yearly records, the survey data and MouseAlert -- tmp/plague_map_vs_spreadsheet.qmd):
#      state-seasons listed in drop_map_seasons lose their plague anchors (set to NA, not to
#      not-plague), as for decision (6). Each is a moderate-severity extent the yearly records don't
#      list, where most surveyed paddocks inside it looked low (trap success < 5%, < 1 burrow per
#      100 m, < 10% of cards chewed) and MouseAlert reports were mostly none or low -- the build-up
#      or tail of a plague rather than plague itself:
#        Spring 2021 NSW   8 of 9 surveyed paddocks low; 19 MouseAlert reports, all none or low.
#        Winter 2020 QLD   5 of 7 low; all 7 MouseAlert reports inside the extent none.
#        Winter 2020 SA    4 of 5 low; 10 of 11 MouseAlert reports none.
#        Spring 2020 SA    4 of 6 low; 15 of 18 MouseAlert reports none.
#        Winter 2020 NSW   9 of 10 low; MouseAlert 8 of 11 medium -- building up, not plague.
#        SA 2021 (Summer to Spring)  surveys mixed; MouseAlert mostly low to medium (2 of 26 high).
#      The drops run after the backward un-anchoring below, so the seasons before a dropped anchor
#      stay unanchored as they were.
#   8) SEVERE EXTENTS ONLY (2026-12-08, decided with the project owner): with plague_severities =
#      "severe" (as _targets.R uses), only paddocks inside a severe extent keep their plague anchor;
#      those inside a moderate extent alone are left unanchored (NA, not not-plague), as for
#      decisions (6) and (7). Moderate activity is patchy and hard to map: inside moderate extents
#      8% of surveyed paddocks were high and 26% of citizen reports were high, against 19% and 47%
#      inside severe extents (12% of reports high where no plague was mapped) --
#      tmp/plague_anchor_proposal.qmd. Tested against all severities: plague anchors in the model
#      data fell from 1,529 to 695 paddock-seasons; the plague state sharpened (mean trap success
#      33 to 43 per 100 trap-nights; 11% to 7% of paddock-seasons) while the medium state kept its
#      level (20 to 23; 16% to 20%); pre-2013 one-season-ahead onset AUC 0.767 vs 0.751 (within the
#      intervals). Anchoring moderate extents as "medium or plague" instead scored higher (0.80)
#      but turned the medium state into a mild default (48% of paddock-seasons), so was rejected.
#      Known cost: Winter 2017, Winter and Spring 2020 and Winter 2022, and all of WA Eastern, have
#      moderate extents only and so no plague anchors; the forecast map's plague calls in WA
#      Central and Eastern dropped away under this rule. Like (7), this runs after the backward
#      un-anchoring, so the seasons before a moderate extent stay unanchored. The zone plague
#      history (r/e_build_zone_plague_history.R) reads these same anchors, so only a severe extent
#      makes a zone count as in plague, or as post-plague afterwards (decided with the project
#      owner, 2026-12-08; the figures above are from a test that still counted moderate extents
#      there).
#   9) WINTER 2026 KWINANA WEST (2026-12-11, decided with the project owner): its severe extent's
#      plague anchors are dropped, as for decision (7): 7 of its 8 surveyed paddocks were low, with
#      no citizen reports, and baiting could explain the low counts. The same review repeated the
#      checks behind (7) and (8) without CSIRO staff's own surveys re-logged in MouseAlert (since
#      dropped, r/a_clean_data_mouse_alert.R): both stand. Most of the report counts listed under
#      (7) were those duplicates, so those drops rest on the surveys; high reports are 57% of the
#      reports in severe extents, 35% in moderate ones and 20% where no plague was mapped.
#  10) PADDOCKS WITH CITIZEN REPORTS ONLY (2026-12-14, decided with the project owner): the panel also
#      holds paddocks known only from citizen reports (MouseAlert, ODK farmer reports), for the plague
#      HMM's citizen-report stream. They carry no map anchors (anchor_paddock_ids), so their reports
#      are weighed against the transitions rather than against maps partly drawn from such reports;
#      and since they are left out of the anchors, they don't change any zone's mapped plague share
#      (r/e_build_zone_plague_history.R).
#
# No multi-season FORWARD persistence/propagation (unlike the old rule's propagate_seasons): the
# old rule's propagation was anchored to a real, documented signal (yearly_plague_occurrence.csv's
# own consecutive-year runs); recent_plague_maps has no equivalent multi-season structure to
# propagate from -- 9 disconnected mapped seasons, not a continuous rated history -- so inventing a
# forward persistence rule here would be untested by the same standard as the coverage tradeoff in
# (1) above. Revisit only with real evidence for how long one of these mapped extents should be
# assumed to persist.
#
# BACKWARD un-anchoring (added 2026-09, decided directly with the project owner): a paddock is
# rarely confirmed in plague the very first season an outbreak actually begins -- detection/mapping
# lags real onset. Forcing plague_state = 1 (decision (3) above) onto the lookback_seasons seasons
# immediately before that SAME paddock's own plague_state = 2 anchor would therefore overstate how
# abruptly the transition happens: those lead-up seasons have no confirmed sign in the map, but
# "not confirmed" isn't the same evidence as condition (3)'s own "confirmed absent" reading of a
# season inside the census window. So a forced plague_state = 1 there is un-anchored back to NA
# (unknown) instead -- not flipped to plague_state = 2, since there's equally no direct evidence
# those seasons WERE in plague, only that ruling them out is overconfident. This only ever loosens
# an existing plague_state = 1 into NA; it never touches an existing plague_state = 2 (even where
# two plague anchors are themselves close enough for their own lookback windows to overlap) and
# never invents a new anchor for a season outside the census window (already NA).
# lookback_seasons defaults to 2, matching the old rule's own propagate_seasons default -- not
# independently re-derived, since there's no equivalent real per-outbreak duration signal here to
# calibrate it against; revisit if a real onset-lag estimate becomes available.
#
# Matching grain: paddock-level point-in-polygon (survey_state_wide's own longitude/latitude against
# recent_plague_maps' polygons for the exact same season + year_adj), not state or subregion --
# the whole point of switching to this data source is the finer spatial grain a hand-digitised map
# offers over a qualitative per-region rating.
#
# Returns survey_state_wide with plague_state added (2L = plague, 1L = not-plague, NA = unanchored)
# -- same coding as the superseded rule, so nothing downstream (r/e_build_hmm_data.R onward) needs
# to change.

anchor_plague_state <- function(survey_state_wide, recent_plague_maps, census_start = "Summer 2013",
                                lookback_seasons = 2, map_season_absence = TRUE,
                                map_season_scope = c("national", "region"),
                                drop_summer_maps = FALSE, drop_map_seasons = NULL,
                                plague_severities = NULL, anchor_paddock_ids = NULL) {

  map_season_scope <- match.arg(map_season_scope)

  # Summer/Autumn/Winter/Spring as one steadily-increasing integer ("quarter"), so "N seasons
  # before" is just subtraction -- Summer's own rank (0) means a Summer 2018 quarter number is
  # exactly 1 more than Spring 2017's, matching r/a_season_info.R's own year_adj convention (a
  # calendar-year-boundary-spanning Summer belongs to the FOLLOWING year_adj) without needing that
  # boundary handled as a special case here.
  season_rank <- c(Summer = 0L, Autumn = 1L, Winter = 2L, Spring = 3L)

  # census_start's own quarter number, parsed from its "<Season> <YYYY>" label.
  census_start_quarter <- as.integer(stringr::str_extract(census_start, "[0-9]{4}")) * 4L +
    season_rank[[stringr::str_extract(census_start, "^[A-Za-z]+")]]

  # The census window ends at the latest season recent_plague_maps covers -- anything after that
  # hasn't been mapped yet, so stays NA (decision (3) above).
  census_end_quarter <- max(recent_plague_maps$year * 4L + season_rank[recent_plague_maps$season])

  result <- survey_state_wide |>
    dplyr::mutate(.row_id = dplyr::row_number(), quarter = year_adj * 4L + season_rank[season])

  # Every paddock-season inside the census window with coordinates -- the only rows that can be
  # anchored at all; everything else stays NA.
  candidate_points <- result |>
    dplyr::filter(quarter >= census_start_quarter, quarter <= census_end_quarter,
                  !is.na(longitude), !is.na(latitude)) |>
    sf::st_as_sf(coords = c("longitude", "latitude"), crs = sf::st_crs(recent_plague_maps), remove = FALSE)

  # Which polygons (of any season) each point falls inside -- one spatial pass over every row,
  # rather than one per season, since a paddock's location is fixed across seasons.
  intersecting_polys <- sf::st_intersects(candidate_points, recent_plague_maps)

  # plague_state = 2 if any of those polygons was mapped for the point's own season + year_adj (any
  # severity, per decision (2) above), else plague_state = 1 (per decision (3) above) -- including
  # every season with no map at all.
  poly_season <- recent_plague_maps$season
  poly_year   <- recent_plague_maps$year
  is_inside <- purrr::pmap_lgl(
    list(intersecting_polys, candidate_points$season, candidate_points$year_adj),
    function(poly_idx, season, year_adj) any(poly_season[poly_idx] == season & poly_year[poly_idx] == year_adj)
  )

  # Decision (8): whether any of the point's own-season polygons has one of the severities that anchor
  # plague (every severity when plague_severities is NULL).
  poly_anchors <- if (is.null(plague_severities)) rep(TRUE, nrow(recent_plague_maps)) else recent_plague_maps$severity %in% plague_severities
  is_inside_anchoring <- purrr::pmap_lgl(
    list(intersecting_polys, candidate_points$season, candidate_points$year_adj),
    function(poly_idx, season, year_adj) any(poly_season[poly_idx] == season & poly_year[poly_idx] == year_adj & poly_anchors[poly_idx])
  )

  anchored <- tibble::tibble(.row_id = candidate_points$.row_id, plague_state = ifelse(is_inside, 2L, 1L),
                             .inside_anchoring = is_inside_anchoring)

  # Decision (4): in a season with a plague mapped anywhere, not-plague anchors are left unanchored.
  # With map_season_scope = "region", a season is "mapped" only within the region (WA or the
  # eastern states, split at 129 E) its plague polygons are in.
  if (map_season_absence) {
    poly_region  <- if (map_season_scope == "region") ifelse(sf::st_coordinates(suppressWarnings(sf::st_centroid(sf::st_geometry(recent_plague_maps))))[, 1] < 129, "west", "east") else "all"
    point_region <- if (map_season_scope == "region") ifelse(candidate_points$longitude < 129, "west", "east") else "all"
    mapped_seasons <- unique(paste(poly_season, poly_year, poly_region))
    in_mapped_season <- paste(candidate_points$season, candidate_points$year_adj, point_region) %in% mapped_seasons
    anchored$plague_state[in_mapped_season & anchored$plague_state == 1L] <- NA_integer_
  }

  result <- dplyr::left_join(result, anchored, by = ".row_id")

  # Un-anchor a forced plague_state = 1 for the SAME paddock in the lookback_seasons immediately
  # before one of that paddock's own plague_state = 2 anchors -- see "BACKWARD un-anchoring" above.
  # Built from the plague_state = 2 anchors as originally computed (before this step runs), so
  # overlapping lookback windows from two nearby plague anchors can never chain into un-anchoring a
  # THIRD paddock's or season's row this rule wasn't actually meant to reach.
  plague_anchor_quarters <- result |>
    dplyr::filter(plague_state == 2L) |>
    dplyr::distinct(paddock_id, quarter)

  lookback_targets <- purrr::map_dfr(seq_len(lookback_seasons), function(k) {
    dplyr::mutate(plague_anchor_quarters, quarter = quarter - k)
  }) |>
    dplyr::distinct(paddock_id, quarter) |>
    dplyr::mutate(.in_lookback = TRUE)

  result <- result |>
    dplyr::left_join(lookback_targets, by = c("paddock_id", "quarter")) |>
    dplyr::mutate(plague_state = dplyr::if_else(
      !is.na(.in_lookback) & plague_state == 1L, NA_integer_, plague_state
    ))

  # Decision (6): plague anchors from Summer maps left unanchored.
  if (drop_summer_maps) {
    result$plague_state[result$plague_state %in% 2L & result$season == "Summer"] <- NA_integer_
  }

  # Decisions (7) and (9): plague anchors in the listed state-seasons or subregion-seasons left unanchored.
  if (length(drop_map_seasons) > 0) {
    dropped <- paste(result$season, result$year_adj, result$state) %in% drop_map_seasons |
      paste(result$season, result$year_adj, result$grdc_subregion) %in% drop_map_seasons
    result$plague_state[result$plague_state %in% 2L & dropped] <- NA_integer_
  }

  # Decision (8): plague anchors inside extents of other severities alone left unanchored.
  result$plague_state[result$plague_state %in% 2L & !(result$.inside_anchoring %in% TRUE)] <- NA_integer_

  # Decision (10): paddocks outside anchor_paddock_ids left unanchored.
  if (!is.null(anchor_paddock_ids)) {
    result$plague_state[!result$paddock_id %in% anchor_paddock_ids] <- NA_integer_
  }

  dplyr::select(result, -.row_id, -quarter, -.in_lookback, -.inside_anchoring)
}
