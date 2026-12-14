# Read the location of each ODK "Report Mouse Activity" farmer report as a map geometry. Used by
# clean_data_odk_farmer_obs() (r/a_clean_data_odk_farmer_obs.R) and the survey-data-intake skill.
#
# The form lets the farmer mark their observation in one of two ways (its location_type question):
#   "boundary"  a drawn polygon (geoshape question gps_area), which may cover several paddocks;
#   "point"     a pin (geopoint question gps_point), standing for the one paddock it's in. ODK Central
#               exports it as separate gps_point-Latitude and gps_point-Longitude columns.
# Reports from form versions before December 2026 are all boundaries, with no location_type or pin
# columns. So the kind of location is judged by which of the two was filled in, not by location_type;
# a report with both counts as a boundary.
#
# A report with neither is left out with a warning (both questions are required in the form, so it
# most likely means the form's column names have changed).
#
# Arguments:
#   raw  the form's submissions table, read with every column as text and R's default column-name
#        repair (so "gps_point-Latitude" is "gps_point.Latitude")
#
# Returns an sf data frame (WGS84), one row per located report: observation_id (ODK's submission
# KEY), is_pin (TRUE for a pin, FALSE for a boundary) and the point or polygon geometry.

read_farmer_report_locations <- function(raw) {

  # Pin columns are missing altogether from an export made before the form had them: treat as blank.
  for (column in setdiff(c("gps_point.Latitude", "gps_point.Longitude"), names(raw))) raw[[column]] <- NA_character_

  # Which kind of location each report has.
  has_boundary <- !is.na(raw$gps_area)
  has_pin <- !has_boundary & !is.na(raw$gps_point.Latitude) & !is.na(raw$gps_point.Longitude)

  # Reports with neither can't be placed.
  no_location <- !has_boundary & !has_pin
  if (any(no_location)) {
    warning("read_farmer_report_locations(): ", sum(no_location), " farmer report(s) with no boundary or pin left out: ",
            paste(raw$KEY[no_location], collapse = ", "))
  }
  raw <- raw[!no_location, ]
  has_pin <- has_pin[!no_location]

  geometries <- lapply(seq_len(nrow(raw)), function(i) {
    # A pin: longitude then latitude, the x/y order sf expects.
    if (has_pin[i]) return(sf::st_point(as.numeric(c(raw$gps_point.Longitude[i], raw$gps_point.Latitude[i]))))
    # A boundary: ODK writes "lat lon altitude accuracy" vertices separated by ";", first vertex repeated last.
    vertices <- strsplit(trimws(strsplit(raw$gps_area[i], ";")[[1]]), " +")
    # Longitude then latitude again.
    sf::st_polygon(list(do.call(rbind, lapply(vertices, function(v) as.numeric(v[2:1])))))
  })

  # KEY is ODK's submission ID: stable across edits (meta-instanceID changes when a submission is edited).
  sf::st_sf(observation_id = raw$KEY, is_pin = has_pin, geometry = sf::st_sfc(geometries, crs = 4326))
}
