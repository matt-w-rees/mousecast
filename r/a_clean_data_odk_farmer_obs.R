# Clean farmer observations of mouse activity from the ODK "Report Mouse
# Activity" form (odk_forms/mouse_activity_report.xlsx) into the same schema
# as MouseAlert (clean_data_mouse_alert(), r/a_clean_data_mouse_alert.R), so
# the two can be bound into data_list's "observations" element.
#
# A report's location is either a pin or a boundary the farmer draws (read by
# read_farmer_report_locations(), r/a_read_farmer_report_locations.R).
#
# A pin stands for one paddock: the one it falls in, or else the nearest within
# snap_dist metres -- the same rule as MouseAlert's points.
#
# A boundary often covers several paddocks, and the observation relates to all
# of them. So each boundary report is
# expanded to one row per paddock it covers, every row carrying the same
# abundance category and the same observation_id. Which paddocks:
#   1. every paddock the polygon overlaps by at least min_overlap of that
#      paddock's own area (default 5%) -- a polygon drawn slightly over a
#      boundary shouldn't pull in the neighbouring paddock;
#   2. if no paddock reaches that, the single nearest paddock within snap_dist
#      metres of the polygon (default 150) -- the same snapping MouseAlert's
#      points get in match_surveys_to_paddocks(), so the two citizen sources
#      behave alike. A paddock the polygon clips (below min_overlap) is at
#      distance zero; several of those are separated by overlap area.
# Each row's observation_match records which rule assigned it: "overlap" (a
# boundary over the paddock), "point" (a pin inside it) or "snapped" (either
# kind, assigned to its nearest paddock).
#
# Each row's longitude/latitude is a point inside its paddock. The rest of
# Section A matches surveys to paddocks by point (load_paddocks(),
# match_surveys_to_paddocks()), so a point guaranteed to sit inside the
# intended paddock makes those steps assign the row to it with no
# polygon-specific handling of their own.
#
# Paddocks are read here directly (ePaddocks, the hand-drawn file and the DAS
# gap-fill file, the same sources and the same IDs as load_paddocks()) rather than taken from the
# pipeline's paddocks_sf target, which is itself built from the cleaned survey
# coordinates this function produces.
#
# A report with no paddock under either rule is dropped, with a printed
# message: without a paddock it can't be linked to covariates downstream.
#
# mouse_abundance keeps the form's four levels here (its "none_seen" as
# "none"), matching MouseAlert; the plague HMM merges none and low into one
# "low" category for both sources (r/e_build_hmm_data.R).
#
# Arguments:
#   files                  file paths in the form's ODK Central CSV export
#                          folder (the whole tracked folder); the submissions
#                          file is picked out by name
#   epaddocks_shp          path to the ePaddocks shapefile
#   custom_paddocks_path   path to the hand-drawn paddocks file (paddocks
#                          missing from ePaddocks), or NULL to use ePaddocks alone
#   gapfill_paddocks_path  path to the DAS gap-fill paddocks file (Mallee
#                          ePaddock gaps, ids stored in the file; see
#                          r/a_build_das_gapfill_paddocks.R), or NULL to skip it
#   min_overlap            smallest share of a paddock's area the polygon must
#                          cover for the report to apply to it (default 0.05)
#   snap_dist              metres within which a pin outside every paddock, or a
#                          boundary with no such paddock, is
#                          snapped to its nearest one (default 150, matching
#                          match_surveys_to_paddocks()); NULL disables snapping
#
# Returns one row per report x paddock, in clean_data_mouse_alert()'s columns
# plus bait_dosage, observation_method, observation_area_ha (NA for a pin) and observation_match.

clean_data_odk_farmer_obs <- function(files,
                                      epaddocks_shp        = "raw_data/predictor_variables/epaddocks/data/DAP/ePaddocks_v3_Australia.shp",
                                      custom_paddocks_path = NULL,
                                      gapfill_paddocks_path = NULL,
                                      min_overlap          = 0.05,
                                      snap_dist            = 150) {

  # The submissions table, picked out of the export folder by its filename.
  submissions_file <- files[grepl("mouse_activity_report\\.csv$", files)]
  if (length(submissions_file) != 1) {
    stop("clean_data_odk_farmer_obs(): expected exactly one mouse_activity_report.csv, found ", length(submissions_file), ".")
  }
  # Every column read as text: a column with no answers yet (e.g. znp_dose) would otherwise be guessed as logical.
  raw <- read.csv(submissions_file, na.strings = c("", "NA"), colClasses = "character")

  # Some paddock polygons fail s2's strict validity checks, so use planar geometry (as load_paddocks() does); restored on exit.
  s2_was_on <- sf::sf_use_s2()
  suppressMessages(sf::sf_use_s2(FALSE))
  on.exit(suppressMessages(sf::sf_use_s2(s2_was_on)), add = TRUE)

  # --- 1. Report locations ---------------------------------------------------
  # Each report's pin or drawn boundary -- see r/a_read_farmer_report_locations.R.
  reports <- read_farmer_report_locations(raw) |>
    # A polygon drawn with crossing edges is repaired rather than erroring in the overlay below.
    sf::st_make_valid() |>
    # Equal-area projection (Australian Albers), for areas in hectares.
    sf::st_transform(crs = 3577)
  # A pin has no area.
  reports$observation_area_ha <- ifelse(reports$is_pin, NA_real_, round(as.numeric(sf::st_area(reports)) / 1e4, 1))

  # --- 2. Candidate paddocks --------------------------------------------------
  # Only ePaddocks within snapping distance of a report are read, not the whole national file.
  search_area <- sf::st_buffer(sf::st_union(sf::st_geometry(reports)), dist = if (is.null(snap_dist)) 0 else snap_dist)
  filter_wkt <- sf::st_as_text(sf::st_transform(search_area, crs = 4326))
  paddocks <- sf::read_sf(epaddocks_shp, wkt_filter = filter_wkt) |>
    dplyr::select(paddock_id = id)
  # Hand-drawn paddocks, numbered from 9000001 in file order exactly as load_paddocks() numbers them.
  if (!is.null(custom_paddocks_path)) {
    custom <- sf::read_sf(custom_paddocks_path) |>
      sf::st_transform(crs = sf::st_crs(paddocks)) |>
      dplyr::mutate(paddock_id = 9000000 + dplyr::row_number()) |>
      dplyr::select(paddock_id)
    # Same geometry column name as the ePaddocks, so the two bind into one layer.
    sf::st_geometry(custom) <- attr(paddocks, "sf_column")
    paddocks <- dplyr::bind_rows(paddocks, custom)
  }
  # DAS gap-fill paddocks near the reports, keeping the paddock_id stored in the file.
  if (!is.null(gapfill_paddocks_path)) {
    gapfill <- sf::read_sf(gapfill_paddocks_path, wkt_filter = filter_wkt) |>
      sf::st_transform(crs = sf::st_crs(paddocks)) |>
      dplyr::select(paddock_id)
    sf::st_geometry(gapfill) <- attr(paddocks, "sf_column")
    paddocks <- dplyr::bind_rows(paddocks, gapfill)
  }
  paddocks <- paddocks |>
    sf::st_make_valid() |>
    sf::st_transform(crs = 3577)
  paddocks$paddock_m2 <- as.numeric(sf::st_area(paddocks))

  # --- 3. Which paddocks each report applies to ------------------------------
  # Every report x paddock pair within snapping distance (an overlapping pair is at distance zero).
  near <- sf::st_is_within_distance(reports, paddocks, dist = if (is.null(snap_dist)) 0 else snap_dist)
  pairs <- data.frame(report_row = rep(seq_along(near), lengths(near)), paddock_row = unlist(near))
  # Metres between the report and the paddock (zero for a pin inside it).
  pairs$distance_m <- as.numeric(sf::st_distance(sf::st_geometry(reports)[pairs$report_row], sf::st_geometry(paddocks)[pairs$paddock_row], by_element = TRUE))
  # Share of the paddock's own area the report covers (zero for a pin, and for pairs that only sit near each other).
  pairs$overlap_m2 <- vapply(seq_len(nrow(pairs)), function(k) {
    overlap <- suppressWarnings(sf::st_intersection(sf::st_geometry(reports)[pairs$report_row[k]], sf::st_geometry(paddocks)[pairs$paddock_row[k]]))
    if (length(overlap) == 0) 0 else sum(as.numeric(sf::st_area(overlap)))
  }, numeric(1))
  pairs$overlap_share <- pairs$overlap_m2 / paddocks$paddock_m2[pairs$paddock_row]
  pairs$observation_id <- reports$observation_id[pairs$report_row]

  # Rule 1: paddocks covered by at least min_overlap of their own area.
  by_overlap <- pairs[pairs$overlap_share >= min_overlap, ]
  by_overlap$observation_match <- rep("overlap", nrow(by_overlap))
  # Rule 2, for pins and any boundary with no such paddock: the nearest paddock within snap_dist, the larger overlap winning between paddocks at the same distance.
  by_snap <- pairs[!(pairs$observation_id %in% by_overlap$observation_id), ] |>
    dplyr::slice_min(order_by = tibble::tibble(distance_m, -overlap_m2), n = 1, with_ties = FALSE, by = observation_id)
  by_snap$observation_match <- rep("snapped", nrow(by_snap))
  # A pin at distance zero is inside its paddock rather than snapped to it.
  by_snap$observation_match[reports$is_pin[by_snap$report_row] & by_snap$distance_m == 0] <- "point"
  matched <- dplyr::bind_rows(by_overlap, by_snap)

  # Reports with no paddock under either rule are dropped, with a message naming them.
  unmatched <- setdiff(reports$observation_id, matched$observation_id)
  if (length(unmatched) > 0) {
    dropped <- raw[raw$KEY %in% unmatched, ]
    message("clean_data_odk_farmer_obs(): dropping ", length(unmatched), " of ", nrow(raw),
            " farmer report(s) with no paddock overlapped or within ", snap_dist, " m: ",
            paste0(dropped$observation_date, " (", dropped$mouse_activity_level, ", ", dropped$KEY, ")", collapse = "; "))
  }

  # A point inside each matched paddock, so the point-based paddock matching downstream assigns the row to it.
  paddock_points <- suppressWarnings(sf::st_point_on_surface(sf::st_geometry(paddocks)[matched$paddock_row])) |>
    sf::st_transform(crs = 4326) |>
    sf::st_coordinates()
  overlap_table <- data.frame(
    observation_id      = matched$observation_id,
    observation_area_ha = reports$observation_area_ha[matched$report_row],
    observation_match   = matched$observation_match,
    longitude           = paddock_points[, "X"],
    latitude            = paddock_points[, "Y"]
  )

  message("clean_data_odk_farmer_obs(): ", dplyr::n_distinct(overlap_table$observation_id), " farmer report(s) assigned to ",
          nrow(overlap_table), " report x paddock row(s) (", sum(overlap_table$observation_match == "snapped"), " snapped to the nearest paddock).")

  # --- 4. Report fields, in the MouseAlert schema ----------------------------
  report_fields <- dplyr::transmute(raw,
    # provenance
    observation_id = KEY,
    data_source    = "odk_farmer_observations",
    project        = "odk_farmer_observations",
    # no named site hierarchy, as for MouseAlert
    region_name    = NA_character_,
    site_name      = NA_character_,
    subsite_name   = NA_character_,
    farmer         = NA_character_,
    # time
    survey_date    = as.Date(observation_date),
    # response: the form's four levels, "none_seen" renamed to MouseAlert's "none"
    mouse_abundance = factor(dplyr::recode(mouse_activity_level, none_seen = "none"),
                             levels = c("none", "low", "medium", "high"), ordered = TRUE),
    # the form has no numeric estimate or crop stage question
    mouse_abundance_estimate = NA_real_,
    crop_stage     = NA_character_,
    # zinc phosphide baiting in the last 2 months: yes / no / unsure, as answered
    bait_history   = baiting_undertaken,
    # dose, asked only when baited; in the other datasets' "ZnP25"/"ZnP50" form
    bait_dosage    = dplyr::recode(znp_dose, znp25 = "ZnP25", znp50 = "ZnP50"),
    # how mice were observed (one or more of the form's options, space-separated; not asked when none were seen)
    observation_method = observation_method,
    comments       = trimws(additional_notes),
    observer_name  = trimws(SubmitterName)
  )

  # One row per report x paddock: the report's fields repeated for each paddock it applies to.
  dplyr::inner_join(report_fields, overlap_table, by = "observation_id") |>
    dplyr::relocate(longitude, latitude, .after = project)
}
