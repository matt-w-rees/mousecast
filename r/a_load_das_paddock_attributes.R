# Load DAS Grain Intel paddock attributes (crop type, prediction probability, max kNDVI, yield,
# harvest and hay-cut dates) for each surveyed ePaddock.
#
# DAS (Digital Agriculture Services) delivers one GeoPackage per state
# (DAS_Grain_Intel_v<version>_<state>.gpkg, one "paddocks" layer each), with satellite-derived
# attributes stored wide: crop_winter_2018 ... crop_winter_2025, crop_summer_2021_22 ...
# crop_summer_2025_26, and matching pred_prob_*, max_kndvi_*, yield_winter_* (wheat/barley/canola
# only) and harvest_date_winter_*/cut_date_winter_* (2021 onwards) columns. See the PDF in the same
# folder for definitions and accuracy (crop type ~92-98% national accuracy; harvest dates skew late,
# 56% within 5 days of the header-recorded date).
#
# ePaddock stays this project's paddock definition (it uses more sophisticated boundary methods than
# DAS's own polygons), so DAS polygons are used only as a source of attributes: each surveyed ePaddock
# takes the attributes of the DAS polygon it overlaps most, and only when the two outlines closely
# agree (intersection-over-union >= min_iou). Where they don't, the DAS polygon describes a different
# area of ground (e.g. it merges the ePaddock with a neighbour, or covers only part of it), so its
# crop type would not be a fair check of what was surveyed -- those ePaddocks are left out rather than
# matched loosely. At min_iou = 0.5, ~82% of surveyed ePaddocks are kept.
#
# Only paddocks with structured surveys (traps/rapid) are processed: MouseAlert's thousands of
# imprecise points would multiply the read and overlay cost for no validation value.
#
# The folder may hold more than one delivery over time; only the latest version's files (the highest
# v<YYYYMMDD> in the file name) are read.
#
# Arguments:
#   das_files    every file under the DAS data folder (the tracked tar_file target); the state
#                GeoPackages are picked out by file-name pattern
#   paddocks_sf  ePaddock (+ hand-drawn) polygons with a paddock_id column
#   data         survey data (surveys_all), used only to find which paddock_ids have structured surveys
#   min_iou      minimum intersection-over-union between ePaddock and DAS polygon to accept the match
#
# Returns a tibble with one row per paddock_id x season_type ("winter"/"summer") x das_season
# ("2021" for winter, "2021_22" for summer), with das_id, iou, das_crop (upper case, DAS vocabulary),
# das_pred_prob, das_max_kndvi, das_yield, das_harvest_date and das_cut_date (Dates; winter only).
load_das_paddock_attributes <- function(das_files, paddocks_sf, data, min_iou = 0.5) {

  # State GeoPackages only (the folder also holds the metadata PDF and .DS_Store files).
  gpkg_files <- das_files[grepl("DAS_Grain_Intel_v\\d{8}_[A-Z]+\\.gpkg$", das_files)]
  if (length(gpkg_files) == 0) stop("No DAS_Grain_Intel_v<version>_<state>.gpkg files found.")

  # Keep only the latest delivery, so an old version left in the folder isn't read twice.
  versions   <- sub(".*DAS_Grain_Intel_v(\\d{8})_.*", "\\1", gpkg_files)
  gpkg_files <- gpkg_files[versions == max(versions)]

  # Paddocks with at least one structured (trap or rapid) survey.
  surveyed_ids <- unique(data$paddock_id[data$data_type %in% c("traps", "rapid") & !is.na(data$paddock_id)])

  # Planar (GEOS) geometry: some ePaddock and DAS polygons fail s2's strict validity checks.
  s2_was_on <- sf::sf_use_s2()
  suppressMessages(sf::sf_use_s2(FALSE))
  on.exit(suppressMessages(sf::sf_use_s2(s2_was_on)), add = TRUE)

  # Surveyed ePaddocks, valid and in Australian Albers (metres) so areas are comparable.
  paddocks <- paddocks_sf |>
    dplyr::filter(paddock_id %in% surveyed_ids) |>
    dplyr::select(paddock_id) |>
    sf::st_make_valid() |>
    sf::st_transform(3577)
  paddocks$paddock_area <- as.numeric(sf::st_area(paddocks))

  # Spatial filter so each ~200-400 MB state file only yields polygons touching a surveyed paddock.
  filter_wkt <- suppressMessages(suppressWarnings(
    paddocks |>
      sf::st_union() |>
      sf::st_transform(4326) |>
      sf::st_as_text()))

  # Read each state's DAS polygons near the surveyed paddocks and stack them.
  das <- purrr::map(gpkg_files, ~ sf::read_sf(.x, layer = "paddocks", wkt_filter = filter_wkt)) |>
    dplyr::bind_rows() |>
    dplyr::rename(das_id = id)

  # DAS geometry in the same projected CRS, with its own area for the intersection-over-union.
  das_geom <- das |>
    dplyr::select(das_id) |>
    sf::st_make_valid() |>
    sf::st_transform(3577)
  das_geom$das_area <- as.numeric(sf::st_area(das_geom))

  # Overlap area of every ePaddock x DAS polygon pair that intersects.
  # suppressWarnings: "attribute variables are assumed to be spatially constant" from st_intersection.
  overlaps <- suppressWarnings(sf::st_intersection(paddocks, das_geom))
  overlaps$overlap_area <- as.numeric(sf::st_area(overlaps))

  # For each ePaddock, the DAS polygon with the largest overlap, kept only if the outlines agree closely.
  matches <- overlaps |>
    sf::st_drop_geometry() |>
    dplyr::slice_max(overlap_area, n = 1, with_ties = FALSE, by = paddock_id) |>
    dplyr::mutate(iou = overlap_area / (paddock_area + das_area - overlap_area)) |>
    dplyr::filter(iou >= min_iou) |>
    dplyr::select(paddock_id, das_id, iou)

  message(nrow(matches), " of ", nrow(paddocks), " surveyed paddocks matched to a DAS polygon (IoU >= ", min_iou, ").")

  # DAS attributes from wide (one column per attribute x season) to long (one row per season).
  das_long <- das |>
    sf::st_drop_geometry() |>
    dplyr::filter(das_id %in% matches$das_id) |>
    dplyr::select(das_id, dplyr::matches("^(crop|pred_prob|max_kndvi|yield|harvest_date|cut_date)_(winter|summer)_")) |>
    # Dates arrive as text; convert before pivoting so each .value column has a single type.
    dplyr::mutate(dplyr::across(dplyr::matches("^(harvest|cut)_date_"), ~ as.Date(substr(.x, 1, 10)))) |>
    tidyr::pivot_longer(-das_id,
                        names_to      = c(".value", "season_type", "das_season"),
                        names_pattern = "^(crop|pred_prob|max_kndvi|yield|harvest_date|cut_date)_(winter|summer)_(.+)$") |>
    dplyr::rename(das_crop         = crop,
                  das_pred_prob    = pred_prob,
                  das_max_kndvi    = max_kndvi,
                  das_yield        = yield,
                  das_harvest_date = harvest_date,
                  das_cut_date     = cut_date)

  # One row per surveyed paddock x DAS season.
  dplyr::inner_join(matches, das_long, by = "das_id", relationship = "many-to-many") |>
    tibble::as_tibble()
}
