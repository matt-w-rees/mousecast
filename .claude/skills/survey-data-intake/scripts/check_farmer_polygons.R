# Check farmer report locations -- drawn boundaries and pins -- (ODK "Report Mouse Activity" form) against the paddock layer
# (ePaddocks + the hand-drawn file + the frozen DAS gap-fill file for Mallee ePaddock gaps), so problems are found before the reports enter the pipeline.
#
# Geometry only: it can say a report and a paddock disagree, not which of the two is wrong.
#
# Each report is assigned to paddocks by the pipeline's own rule (clean_data_odk_farmer_obs(),
# r/a_clean_data_odk_farmer_obs.R): every paddock it covers by at least min_overlap of the paddock's
# area; a pin, or a boundary covering none that much, goes to the nearest paddock within snap_dist
# metres (the one it's in, if any); otherwise dropped. The two thresholds
# are read from that function's defaults so this check can't drift from the pipeline; the pipeline
# function itself is also run, and any report whose paddock count differs is reported.
#
# Usage, from the project root:
#   Rscript .claude/skills/survey-data-intake/scripts/check_farmer_polygons.R [out_dir] [--since=YYYY-MM-DD]
#     out_dir   where outputs go (default tmp/intake/farmer_polygons_<today>)
#     --since   only reports submitted on or after this date (default: all)
#
# Outputs in out_dir:
#   reports.csv          one row per report: number, date, level, submitter, ODK review state, area,
#                        paddocks assigned, share of the report on no paddock, flags
#   report_paddocks.csv  one row per report x nearby paddock (within context_dist): overlap, distance,
#                        whether the pipeline assigns it, and by which rule
#   review.gpkg          layers "reports", "paddocks" (nearby, with assignment), "das_paddocks"
#                        (nearby DAS polygons) and "candidate_hand_drawn" (for reports flagged
#                        no_paddock_under: the DAS polygons the report matches, or else the report
#                        area on no paddock), for checking in QGIS
#
# DAS Grain Intel polygons (confidential licence; outputs stay in git-ignored tmp/) are a second
# opinion where ePaddock has a gap -- ePaddock misses many paddocks, e.g. among Mallee sandhills.
# The pipeline doesn't use DAS geometry; here it only suggests what a hand-drawn paddock could be.
#   maps/report_<n>.png  a map per flagged report

suppressPackageStartupMessages({
  library(sf)
  library(dplyr)
  library(ggplot2)
})

# --- Settings -------------------------------------------------------------------------------------

# Command-line arguments: an optional output folder and an optional --since date.
args <- commandArgs(trailingOnly = TRUE)
since_arg <- sub("^--since=", "", grep("^--since=", args, value = TRUE))
since <- if (length(since_arg) == 1) as.Date(since_arg) else as.Date("1900-01-01")
out_arg <- grep("^--", args, value = TRUE, invert = TRUE)
out_dir <- if (length(out_arg) == 1) out_arg else file.path("tmp", "intake", paste0("farmer_polygons_", Sys.Date()))
dir.create(file.path(out_dir, "maps"), recursive = TRUE, showWarnings = FALSE)

# Input locations, as _targets.R gives them.
export_dir <- "raw_data/survey_data/odk/odk_farmer_observations"
hand_drawn_path <- "raw_data/predictor_variables/paddocks_by_hand/paddocks_by_hand.gpkg"
gapfill_path <- "raw_data/predictor_variables/paddocks_by_hand/paddocks_das_gapfill.gpkg"

# The pipeline's matching rule and ePaddock path, taken from the cleaning function's own defaults.
source("r/a_clean_data_odk_farmer_obs.R")
# Reads each report's pin or boundary, as the pipeline does.
source("r/a_read_farmer_report_locations.R")
pipeline_defaults <- formals(clean_data_odk_farmer_obs)
min_overlap <- eval(pipeline_defaults$min_overlap)
snap_dist <- eval(pipeline_defaults$snap_dist)
epaddocks_shp <- eval(pipeline_defaults$epaddocks_shp)

# Paddocks this far (m) from a report are kept for context in the tables and maps, assigned or not.
context_dist <- 500

# Flag thresholds (this check's own choices, not pipeline settings).
# A report with more than this share of its area on no paddock may need a hand-drawn paddock.
uncovered_flag <- 0.25
# An assigned paddock the report covers less than this share of is only partly reported on.
partial_flag <- 0.5
# Whether that is a spill or a merged paddock depends on how much of the report the paddock holds:
# at least this share means the report sits inside it.
inside_flag <- 0.5
# An assigned paddock smaller than this (ha) may be a house block or yard rather than crop.
small_paddock_ha <- 10
# A DAS polygon with at least this share of its own area inside a report matches the reported field.
das_inside_min <- 0.5

# Latest DAS delivery's state files (skipped if the folder is missing).
das_files <- list.files("raw_data/predictor_variables/das_grain_data", pattern = "DAS_Grain_Intel_v\\d{8}_[A-Z]+\\.gpkg$",
                        full.names = TRUE, recursive = TRUE)
das_versions <- sub(".*_v(\\d{8})_.*", "\\1", das_files)
das_files <- das_files[das_versions == suppressWarnings(max(das_versions))]

# Planar geometry: some paddock polygons fail s2's validity checks (as in the pipeline).
suppressMessages(sf_use_s2(FALSE))

# --- Reports --------------------------------------------------------------------------------------

# Every column as text, as the pipeline reads it.
raw <- read.csv(file.path(export_dir, "mouse_activity_report.csv"), na.strings = c("", "NA"), colClasses = "character")

# Reports numbered by submission time (1 = earliest), so numbers stay put as new reports arrive.
raw <- raw[order(raw$SubmissionDate), ]
raw$report <- seq_len(nrow(raw))

# Only reports submitted since the requested date.
raw <- raw[as.Date(substr(raw$SubmissionDate, 1, 10)) >= since, ]
if (nrow(raw) == 0) stop("No reports submitted since ", since, ".")

# Each report's pin or boundary, read by the pipeline's own function; a report with neither is left out.
locations <- read_farmer_report_locations(raw)
raw <- raw[match(locations$observation_id, raw$KEY), ]

# Reports in Australian Albers (m), with the fields a reviewer needs.
reports <- st_sf(
  report         = raw$report,
  observation_id = raw$KEY,
  date           = raw$observation_date,
  level          = raw$mouse_activity_level,
  submitter      = raw$SubmitterName,
  review_state   = raw$ReviewState,
  notes          = raw$additional_notes,
  is_pin         = locations$is_pin,
  geometry       = st_geometry(locations)
) |>
  st_make_valid() |>
  st_transform(3577)
# A pin has no area.
reports$area_ha <- ifelse(reports$is_pin, NA_real_, round(as.numeric(st_area(reports)) / 1e4, 1))

# --- Paddocks near the reports --------------------------------------------------------------------

# Only ePaddocks within context distance of a report are read, not the national file.
search_wkt <- st_as_text(st_transform(st_buffer(st_union(st_geometry(reports)), context_dist), 4326))
epaddocks <- read_sf(epaddocks_shp, wkt_filter = search_wkt) |>
  transmute(paddock_id = id, source = "ePaddock")

# Hand-drawn paddocks, numbered 9000001 onwards in file order exactly as the pipeline numbers them.
hand_drawn <- read_sf(hand_drawn_path) |>
  st_transform(st_crs(epaddocks)) |>
  mutate(paddock_id = 9000000 + row_number(), source = "hand-drawn") |>
  select(paddock_id, source)
st_geometry(hand_drawn) <- attr(epaddocks, "sf_column")

# DAS gap-fill paddocks near the reports, with the paddock_id stored in the file (as the pipeline reads them).
gapfill <- read_sf(gapfill_path, wkt_filter = search_wkt) |>
  st_transform(st_crs(epaddocks)) |>
  transmute(paddock_id, source = "DAS gap-fill")
st_geometry(gapfill) <- attr(epaddocks, "sf_column")

# All three sources together, valid, in Albers, with areas.
paddocks <- bind_rows(epaddocks, hand_drawn, gapfill) |>
  st_make_valid() |>
  st_transform(3577)
paddocks <- paddocks[lengths(st_is_within_distance(paddocks, reports, context_dist)) > 0, ]
paddocks$paddock_ha <- as.numeric(st_area(paddocks)) / 1e4

# DAS polygons near the reports, with their last two winter crops for context.
das <- lapply(das_files, function(f) {
  d <- read_sf(f, wkt_filter = search_wkt)
  if (nrow(d) == 0) return(NULL)
  transmute(d, das_id = id, crop_2024 = crop_winter_2024, crop_2025 = crop_winter_2025)
})
das <- bind_rows(das)
# No DAS files or none nearby: an empty layer, so the maps and outputs still work.
if (nrow(das) == 0) {
  das <- st_sf(das_id = integer(0), crop_2024 = character(0), crop_2025 = character(0), das_ha = numeric(0), geometry = st_sfc(crs = 3577))
} else {
  das <- das |>
    st_make_valid() |>
    st_transform(3577)
  das$das_ha <- as.numeric(st_area(das)) / 1e4
}

# --- Report x paddock pairs -----------------------------------------------------------------------

# Every report x paddock pair within context distance.
near <- st_is_within_distance(reports, paddocks, context_dist)
pairs <- data.frame(report_row = rep(seq_along(near), lengths(near)), paddock_row = unlist(near))

# Distance between the two (zero when they touch or overlap).
pairs$distance_m <- round(as.numeric(st_distance(st_geometry(reports)[pairs$report_row], st_geometry(paddocks)[pairs$paddock_row], by_element = TRUE)))

# Overlap area, as a share of the paddock (the pipeline's measure) and of the report.
pairs$overlap_ha <- vapply(seq_len(nrow(pairs)), function(k) {
  overlap <- suppressWarnings(st_intersection(st_geometry(reports)[pairs$report_row[k]], st_geometry(paddocks)[pairs$paddock_row[k]]))
  if (length(overlap) == 0) 0 else sum(as.numeric(st_area(overlap))) / 1e4
}, numeric(1))
pairs$share_of_paddock <- pairs$overlap_ha / paddocks$paddock_ha[pairs$paddock_row]
pairs$share_of_report <- pairs$overlap_ha / reports$area_ha[pairs$report_row]

# Identifiers alongside the row indices.
pairs$report <- reports$report[pairs$report_row]
pairs$paddock_id <- paddocks$paddock_id[pairs$paddock_row]
pairs$paddock_source <- paddocks$source[pairs$paddock_row]
pairs$paddock_ha <- paddocks$paddock_ha[pairs$paddock_row]

# Pipeline rule 1: paddocks covered by at least min_overlap of their area.
pairs$rule <- ifelse(pairs$share_of_paddock >= min_overlap, "overlap", NA_character_)

# Pipeline rule 2, for reports with none: the nearest paddock within snap_dist, larger overlap first.
no_overlap <- setdiff(reports$report, pairs$report[!is.na(pairs$rule)])
snap_rows <- pairs |>
  mutate(row = row_number()) |>
  filter(report %in% no_overlap, distance_m <= snap_dist) |>
  slice_min(order_by = tibble::tibble(distance_m, -overlap_ha), n = 1, with_ties = FALSE, by = report) |>
  pull(row)
pairs$rule[snap_rows] <- "snapped"
# A pin inside its paddock isn't snapped.
pin_inside <- snap_rows[reports$is_pin[pairs$report_row[snap_rows]] & pairs$distance_m[snap_rows] == 0]
pairs$rule[pin_inside] <- "point"
pairs$assigned <- !is.na(pairs$rule)

# --- Flags per report -----------------------------------------------------------------------------

# Share of each report's area that lies on no paddock at all.
covered_ha <- vapply(seq_len(nrow(reports)), function(i) {
  under <- paddocks[lengths(st_intersects(paddocks, reports[i, ])) > 0, ]
  if (nrow(under) == 0) return(0)
  # A pin has no area to overlap (its share is set below).
  if (reports$is_pin[i]) return(NA_real_)
  overlap <- suppressWarnings(st_intersection(st_geometry(reports)[i], st_union(st_geometry(under))))
  if (length(overlap) == 0) 0 else sum(as.numeric(st_area(overlap))) / 1e4
}, numeric(1))
# A pin is either on a paddock (0) or not (1).
reports$uncovered_share <- ifelse(reports$is_pin, as.numeric(lengths(st_intersects(reports, paddocks)) == 0),
                                  round(1 - covered_ha / reports$area_ha, 2))

# Share of each report on DAS polygons, and the DAS polygons it matches (mostly inside the report).
das_match <- lapply(seq_len(nrow(reports)), function(i) {
  if (nrow(das) == 0) return(list(cover = NA_real_, ids = integer(0)))
  hit <- das[lengths(st_intersects(das, reports[i, ])) > 0, ]
  if (nrow(hit) == 0) return(list(cover = 0, ids = integer(0)))
  # A pin matches the DAS polygon it falls in.
  if (reports$is_pin[i]) return(list(cover = 1, ids = hit$das_id))
  # Overlap of each DAS polygon with the report.
  overlap_ha <- vapply(seq_len(nrow(hit)), function(k) {
    o <- suppressWarnings(st_intersection(st_geometry(hit)[k], st_geometry(reports)[i]))
    if (length(o) == 0) 0 else sum(as.numeric(st_area(o))) / 1e4
  }, numeric(1))
  list(cover = min(1, sum(overlap_ha) / reports$area_ha[i]), ids = hit$das_id[overlap_ha / hit$das_ha >= das_inside_min])
})
reports$das_cover_share <- round(vapply(das_match, `[[`, numeric(1), "cover"), 2)
reports$das_match_ids <- vapply(das_match, function(m) paste(m$ids, collapse = " "), "")

# Each report's assigned paddocks.
assigned <- pairs[pairs$assigned, ]

# One row per report: assignment summary and flags.
report_table <- st_drop_geometry(reports) |>
  rowwise() |>
  mutate(
    paddocks_assigned = sum(assigned$report == report),
    rule = if (paddocks_assigned == 0) "dropped" else unique(assigned$rule[assigned$report == report]),
    # Each flag: a short name for what a reviewer should look at.
    flags = paste(c(
      # No paddock under either rule: the report is lost.
      if (paddocks_assigned == 0) "dropped",
      # Assigned by snapping: it covers no paddock, so the snapped neighbour may be the wrong field.
      if (rule == "snapped") "snapped_to_neighbour",
      # Much of the report on no paddock: likely a paddock missing from the layer.
      if (uncovered_share > uncovered_flag) "no_paddock_under",
      # A partly covered paddock that holds most of the report: the report sits inside it, so ePaddock
      # may merge several real paddocks and the observation spreads over ground not reported on.
      if (any(assigned$report == report & assigned$rule == "overlap" & assigned$share_of_paddock < partial_flag &
              assigned$share_of_report >= inside_flag)) "inside_large_paddock",
      # A partly covered paddock holding little of the report: the report's edge spills into a
      # neighbour (a boundary disagreement), which still gets the observation.
      if (any(assigned$report == report & assigned$rule == "overlap" & assigned$share_of_paddock < partial_flag &
              assigned$share_of_report < inside_flag)) "edge_spill",
      # A small assigned paddock: possibly a house block or yard rather than crop.
      if (any(assigned$report == report & assigned$paddock_ha < small_paddock_ha)) "small_paddock",
      # Flagged in ODK Central.
      if (!is.na(review_state) && review_state %in% c("hasIssues", "rejected")) paste0("odk_", review_state)
    ), collapse = "; ")
  ) |>
  ungroup() |>
  arrange(report)

# --- Cross-check against the pipeline function ----------------------------------------------------

# Run the pipeline's own cleaning on the same export and count paddocks per report.
pipeline_rows <- suppressMessages(clean_data_odk_farmer_obs(
  list.files(export_dir, full.names = TRUE, recursive = TRUE),
  custom_paddocks_path = hand_drawn_path,
  gapfill_paddocks_path = gapfill_path
))
pipeline_counts <- count(pipeline_rows, observation_id, name = "pipeline_paddocks")
check <- report_table |>
  left_join(pipeline_counts, by = "observation_id") |>
  mutate(pipeline_paddocks = coalesce(pipeline_paddocks, 0L)) |>
  filter(pipeline_paddocks != paddocks_assigned)
if (nrow(check) > 0) {
  warning("Paddock counts differ from clean_data_odk_farmer_obs() for report(s) ", paste(check$report, collapse = ", "),
          ": this check has drifted from the pipeline rule.")
}

# --- Outputs --------------------------------------------------------------------------------------

# Report and pair tables.
write.csv(report_table, file.path(out_dir, "reports.csv"), row.names = FALSE)
pairs |>
  transmute(report, paddock_id, paddock_source, paddock_ha = round(paddock_ha, 1), distance_m,
            overlap_ha = round(overlap_ha, 1), share_of_paddock = round(share_of_paddock, 2),
            share_of_report = round(share_of_report, 2), assigned, rule) |>
  arrange(report, desc(overlap_ha), distance_m) |>
  write.csv(file.path(out_dir, "report_paddocks.csv"), row.names = FALSE)

# GIS layers in WGS84, the hand-drawn file's CRS, so a candidate can be pasted straight into it.
gpkg <- file.path(out_dir, "review.gpkg")
if (file.exists(gpkg)) invisible(file.remove(gpkg))
reports |>
  left_join(select(report_table, report, paddocks_assigned, rule, flags), by = "report") |>
  st_transform(4326) |>
  st_write(gpkg, layer = "reports", quiet = TRUE)
paddocks |>
  mutate(assigned_to = vapply(paddock_id, function(id) paste(assigned$report[assigned$paddock_id == id], collapse = ", "), "")) |>
  st_transform(4326) |>
  st_write(gpkg, layer = "paddocks", quiet = TRUE, append = FALSE)

# Nearby DAS polygons, for comparing outlines in QGIS.
if (nrow(das) > 0) {
  das |>
    st_transform(4326) |>
    st_write(gpkg, layer = "das_paddocks", quiet = TRUE, append = FALSE)
}

# Candidate hand-drawn paddocks for each no_paddock_under report: each DAS polygon the report
# matches (one candidate per real paddock), or else the part of the report on no paddock.
needs_paddock <- report_table$report[grepl("no_paddock_under", report_table$flags)]
candidates <- bind_rows(lapply(needs_paddock, function(n) {
  r <- st_geometry(reports)[reports$report == n]
  ids <- das_match[[which(reports$report == n)]]$ids
  if (length(ids) > 0) {
    return(st_sf(report = n, source = "DAS", das_id = ids, geometry = st_geometry(das)[match(ids, das$das_id)]))
  }
  # A pin off every DAS polygon gives no outline to suggest.
  if (reports$is_pin[reports$report == n]) return(NULL)
  under <- st_geometry(paddocks)[lengths(st_intersects(paddocks, st_sf(geometry = r))) > 0]
  st_sf(report = n, source = "drawing", das_id = NA_integer_,
        geometry = if (length(under) == 0) r else suppressWarnings(st_difference(r, st_union(under))))
}))
if (nrow(candidates) > 0) {
  candidates |>
    st_transform(4326) |>
    st_write(gpkg, layer = "candidate_hand_drawn", quiet = TRUE, append = FALSE)
}

# A map per flagged report: nearby paddocks (filled if assigned, labelled with id and % covered)
# under the report's outline in red.
flagged <- report_table[report_table$flags != "", ]
for (n in flagged$report) {
  r <- reports[reports$report == n, ]
  nearby <- paddocks[paddocks$paddock_id %in% pairs$paddock_id[pairs$report == n], ] |>
    left_join(filter(pairs, report == n) |> select(paddock_id, share_of_paddock, rule), by = "paddock_id") |>
    # A factor with every level, so the legend and colours are the same on every map.
    mutate(fill = factor(coalesce(rule, "not assigned"), levels = c("overlap", "point", "snapped", "not assigned")),
           label = paste0(paddock_id, if_else(share_of_paddock > 0, paste0("\n", round(100 * share_of_paddock), "%"), "")))
  info <- flagged[flagged$report == n, ]
  # Frame: the report and every paddock assigned to it (so a large assigned paddock is shown whole),
  # plus a margin, so neighbours and gaps around them are visible.
  frame <- st_bbox(st_buffer(c(st_geometry(r), st_geometry(nearby)[!is.na(nearby$rule)]), 400))
  p <- ggplot() +
    geom_sf(data = nearby, aes(fill = fill), colour = "grey30", linewidth = 0.3) +
    scale_fill_manual(values = c(overlap = "#a6d96a", point = "#1a9641", snapped = "#fdae61", `not assigned` = "grey92"), name = "Pipeline assignment", drop = FALSE) +
    # DAS polygons as dashed blue outlines, a second opinion on where the paddocks are.
    geom_sf(data = if (nrow(das) > 0) das[lengths(st_is_within_distance(das, r, context_dist)) > 0, ] else das,
            fill = NA, colour = "#2c7bb6", linewidth = 0.4, linetype = "22") +
    geom_sf(data = r, fill = NA, colour = "#d7191c", linewidth = 0.9, size = 3) +
    # Labels only for paddocks inside the frame, as a point on each paddock's surface.
    ggrepel::geom_text_repel(data = suppressWarnings(st_point_on_surface(nearby)), aes(geometry = geometry, label = label),
                             stat = "sf_coordinates", size = 2.6, min.segment.length = 0, seed = 1) +
    coord_sf(xlim = frame[c("xmin", "xmax")], ylim = frame[c("ymin", "ymax")], crs = 3577, datum = NA, expand = FALSE) +
    labs(title = paste0("Report ", n, ": ", info$level, ", ", info$date, " (", info$submitter, "), ", if (info$is_pin) "pin" else paste(info$area_ha, "ha")),
         subtitle = paste0("Flags: ", info$flags, "\nOn no paddock: ", round(100 * info$uncovered_share), "% of the report; on DAS polygons: ",
                           round(100 * info$das_cover_share), "%", if (info$das_match_ids != "") paste0("\nMatches DAS ", info$das_match_ids) else "",
                           "\nRed = report; dashed blue = DAS polygons"),
         x = NULL, y = NULL) +
    theme_minimal(base_size = 10) +
    theme(legend.position = "bottom")
  # A report with no paddock nearby draws an empty paddock layer, whose harmless scale warning is silenced.
  suppressWarnings(ggsave(file.path(out_dir, "maps", paste0("report_", n, ".png")), p, width = 7, height = 7, dpi = 110, bg = "white"))
}

# --- Console summary ------------------------------------------------------------------------------

cat("\nFarmer polygon check:", nrow(report_table), "report(s);", nrow(flagged), "flagged.\n")
cat("Pipeline rule: min_overlap =", min_overlap, "of a paddock's area, snap_dist =", snap_dist, "m.\n\n")
print(as.data.frame(select(report_table, report, date, level, submitter, area_ha, paddocks_assigned, rule, uncovered_share, das_cover_share, das_match_ids, flags)), row.names = FALSE)
cat("\nOutputs in", out_dir, "\n")
