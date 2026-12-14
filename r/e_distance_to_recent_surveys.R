# Each forecast cell's distance to the nearest paddock with a recent structured survey, so the grower
# forecast can fade cells that have no survey anywhere near them
# (quarto_reports/mouseforecast.com/model_forecast.qmd, figure 1).
#
# Why: away from surveys the forecast map is the conditions-only forecast, with nothing on the ground to
# check it against. Near Ceduna (Summer 2027 forecast) the model called a high level at 67% from a record
# rainfall whiplash alone, 170 km from the nearest surveyed paddock; the map's own certainty shading
# reflects only the state probabilities, so it drew those cells as confidently as surveyed ones.
#
# Only structured surveys count (traps, active burrows or chew cards). Citizen reports don't feed the
# forecast, so a cell beside a report alone has no more behind its forecast than one far from everything
# (the one report near Ceduna that season said "low").
#
# "Recent" is the last `recent_seasons` seasons up to the latest season with any structured survey in
# the panel -- a year by default, so a paddock surveyed once a year still counts.
#
# Arguments:
#   cells              a data frame of forecast cells with cell, x and y (longitude, latitude) columns,
#                      e.g. spread_current_state()'s output (r/e_spread_current_state.R)
#   survey_state_wide  the paddock x season panel (r/c_build_survey_state_wide.R): paddock_id, longitude,
#                      latitude, season, year_adj and each survey type's counts
#   recent_seasons     how many seasons back a survey counts as recent (default 4)
#
# Returns one row per cell: cell, km_to_survey (distance to the nearest recently surveyed paddock, km).

distance_to_recent_surveys <- function(cells, survey_state_wide, recent_seasons = 4) {

  # Seasons as one steadily increasing number, so "the last four seasons" is a subtraction.
  season_rank <- c(Summer = 0L, Autumn = 1L, Winter = 2L, Spring = 3L)

  # Paddock-seasons with a structured survey of any type, and coordinates.
  surveyed <- survey_state_wide |>
    dplyr::mutate(quarter = year_adj * 4L + season_rank[as.character(season)]) |>
    dplyr::filter(!is.na(number_mice_caught_session) | !is.na(burrow_total_count) | !is.na(chewcards_deployed),
                  !is.na(longitude), !is.na(latitude))

  # The paddocks surveyed within the recent seasons.
  recent <- surveyed |>
    dplyr::filter(quarter > max(quarter) - recent_seasons) |>
    dplyr::distinct(paddock_id, longitude, latitude)

  # Great-circle distance from every cell to every recent paddock (metres), then each cell's nearest.
  distances <- terra::distance(cbind(cells$x, cells$y), cbind(recent$longitude, recent$latitude), lonlat = TRUE)

  tibble::tibble(cell = cells$cell, km_to_survey = apply(distances, 1, min) / 1000)
}
