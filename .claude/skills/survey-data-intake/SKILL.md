---
name: survey-data-intake
description: Check a fresh survey data export before it goes through the pipeline -- farmer report polygons against paddock boundaries first (ePaddocks + hand-drawn), with maps, tables and a QGIS layer of candidate hand-drawn paddocks. Use whenever new ODK exports, farmer reports or other survey data arrive, or the user asks to check, review or assess new survey data, farmer polygons or paddock assignments.
---

# Survey data intake checks

One module per new-data check. Each runs as a standalone script from the project root, reads the raw export plus the paddock layer, and writes its outputs to `tmp/intake/` (git-ignored). Nothing here edits raw data, the paddock files or the pipeline: findings go to the user, who decides each fix.

| Module | Status | Script |
|---|---|---|
| 1. Farmer report polygons | built | `scripts/check_farmer_polygons.R` |
| 2. Unmatched survey points (no paddock within snapping distance) | planned | -- |
| 3. Boundary-split surveys (one transect matched to touching paddocks) | planned | -- |
| 4. Same-date surveys from different sites collapsed into one paddock | planned | -- |
| 5. Crop record anomalies | planned | -- |

The checks compare geometry, with DAS Grain Intel polygons (`raw_data/predictor_variables/das_grain_data/`, latest delivery) as a second opinion where ePaddock has gaps; no satellite imagery for now (the user's choice). ePaddock misses many paddocks, notably among Mallee sandhills, and DAS usually maps them. The pipeline defines paddocks from ePaddock, the hand-drawn file and, in the SA Vic Mallee only, a frozen DAS gap-fill file (`paddocks_das_gapfill.gpkg`, ids from 8000001, built once by `r/a_build_das_gapfill_paddocks.R`; the user's decision, since 14% of the Mallee's cropped land had no ePaddock against 1–3% elsewhere). Outside that file, DAS geometry is only a suggestion for a hand-drawn paddock. DAS is confidential: its geometry stays in git-ignored outputs, never in anything committed or published.

## Module 1: farmer report polygons

Farmer reports (ODK "Report Mouse Activity" form, export in `raw_data/survey_data/odk/odk_farmer_observations/`) carry a pin or a boundary the farmer draws. `clean_data_odk_farmer_obs()` (`r/a_clean_data_odk_farmer_obs.R`) assigns a pin to the paddock it falls in, and a boundary to every paddock it covers by at least 5% of the paddock's area, otherwise the nearest paddock within 150 m, otherwise drops it. The script applies that same rule (reading the thresholds from the function's defaults) and flags where the outcome looks wrong.

### Steps

1. **Check the export is the new one.** The user exports it by hand from ODK Central into the folder above, so check the file's date and the latest `SubmissionDate` first.
2. **Run the check**, all reports or only recent ones:
   `Rscript .claude/skills/survey-data-intake/scripts/check_farmer_polygons.R [out_dir] [--since=YYYY-MM-DD]`
   The default `out_dir` is `tmp/intake/farmer_polygons_<today>`. It takes about a minute.
3. **Look out for a drift warning.** The script also runs the pipeline function and warns if any report's paddock count differs. That means the cleaning rule changed: update the script before trusting the flags.
4. **Look at every map** in `out_dir/maps/` (one per flagged report) with the Read tool before describing a report. The table alone hides how a polygon sits against its neighbours.
5. **Report back** grouped by flag (below), most consequential first: wrongly assigned before dropped, dropped before spills. Give report numbers, level, area, paddock ids and what the map shows, and point the user to `review.gpkg` for QGIS.

### Outputs

- `reports.csv`: one row per report. Reports are numbered by submission time, so a number stays the same as new reports arrive.
- `report_paddocks.csv`: every report x paddock pair within 500 m, with overlap shares, distance and the pipeline's assignment.
- `reports.csv` also gives `das_cover_share` (share of the report on DAS polygons) and `das_match_ids` (DAS polygons with at least half their area inside the report, i.e. the fields the farmer drew).
- `review.gpkg`: layers `reports`, `paddocks` (nearby, with `assigned_to`), `das_paddocks` and `candidate_hand_drawn`. Candidates are the matching DAS polygons (`source = "DAS"`, one per real paddock), or the report's area on no paddock (`source = "drawing"`) when no DAS polygon matches.
- `maps/report_<n>.png`: assigned paddocks filled (light green = overlap, dark green = pin inside, orange = snapped), labelled with paddock id and % covered; DAS polygons dashed blue; the report outline in red.

### Flags and what to suggest

| Flag | Meaning | Usual suggestion |
|---|---|---|
| `snapped_to_neighbour` | Covers no paddock, so it was snapped to one within 150 m. The neighbour is probably not the reported field. | The most serious flag, as it is silently wrong. A hand-drawn paddock for the report's field. |
| `dropped` | No paddock under or within 150 m, so the pipeline loses the report. | A hand-drawn paddock if the area is cropped. |
| `no_paddock_under` | More than 25% of the report's area is on no paddock, or a pin is outside every paddock. | Its `candidate_hand_drawn` geometry: the matching DAS polygons if any (usually a close fit), else the clipped drawing. |
| `inside_large_paddock` | An assigned paddock holds most of the report, but the report covers less than half of it. ePaddock may merge several real paddocks. | Check whether DAS splits the ePaddock there (dashed lines across it on the map), then ask the user. If it is several paddocks, a hand-drawn paddock for the reported part. |
| `edge_spill` | The report's edge reaches into a neighbour (5–50% of that paddock), which also gets the observation. | Usually a sketching imprecision. Raise it if a whole extra paddock is pulled in on a small overlap. |
| `small_paddock` | An assigned paddock is under 10 ha, possibly a house block or yard rather than crop. | Check whether it is a crop paddock. |
| `odk_hasIssues`, `odk_rejected` | Flagged in ODK Central. | Ask the user to check the submission there. |

Also mention submitters that look like tests (staff accounts such as "CSIRO" or the user's own name), but don't drop them: the user decided early submissions are real.

### Fixing (only with the user's approval)

- **Hand-drawn paddocks:** `raw_data/predictor_variables/paddocks_by_hand/paddocks_by_hand.gpkg` (WGS84, geometry only). The pipeline numbers them `9000000 + row number`, so **only ever append**: deleting or reordering rows renumbers every later paddock and breaks its survey history. The user usually draws them in QGIS. Offer the `candidate_hand_drawn` geometry as a start.
- **Never edit the ODK export.** A wrong polygon is fixed in ODK Central (by the user) or by a hand-drawn paddock.
- **Mallee gap-fill file:** never rebuild it (its builder refuses to overwrite). A missing Mallee paddock that DAS has but the file lacks (e.g. cropped fewer than 3 winters) goes in the hand-drawn file like any other.
- Editing the hand-drawn file reruns the paddock-matching targets, and everything downstream, at the next `tar_make()`.

## Adding a module

Follow module 1's pattern: one script in `scripts/`, raw inputs read directly, the pipeline's own rule reused (source the `r/` function, take its defaults) with a cross-check that warns on drift, outputs to `tmp/intake/<module>_<date>/` (tables, maps for Claude to view, a gpkg for QGIS), and a flags table in this file. Existing open lists in memory already describe modules 3–5 (boundary-split surveys, parallel-survey dedup, crop record errors), and `derived_data/survey_sites/unmatched_paddock_sites/` holds the pipeline's own unmatched-point output for module 2.
