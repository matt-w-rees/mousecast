# Data checks: reviewing field crop records against DAS

The three CSVs in this folder list survey records whose location, crop or crop stage looks wrong. Each file covers one kind of fix, and they're numbered in the order to work through them. They're rebuilt on every `tar_make()` by `flag_das_crop_conflicts()` (`r/a_flag_das_crop_conflicts.R`). That function's header has the full rules and rationale.

**Confidential.** The CSVs contain values from the DAS Grain Intel dataset, which is licensed private and confidential. Don't share them, and don't commit them (this folder is git-ignored, except this README).

## The three files

| File | One row per | Fix |
|---|---|---|
| `1_paddock_location.csv` | Paddock whose survey point is probably in the wrong paddock | One coordinate correction for the whole paddock |
| `2_crop_type.csv` | Survey record with a wrong-looking crop | Correct the crop at its source |
| `3_crop_stage.csv` | Survey record with only a wrong-looking crop stage | Correct the stage at its source |

Each record appears in one file only. A crop-type record that also has a stage flag stays in file 2, with its stage columns filled in.

Work in order. Fixing a paddock's location in file 1 resolves all its crop conflicts at once, so those records aren't repeated in files 2 and 3. Some records from those paddocks do still appear in 2 and 3: their stubble and calendar checks use only the field data, so they don't depend on the location.

## What's checked

Each structured survey (traps and rapid assessment) is compared with:

1. **DAS crop type** (`crop_check`, 2018 onwards). DAS is a satellite crop-type map for each paddock. It's only used where it's confident (prediction probability >= 0.5) and where its paddock outline closely matches our ePaddock. ePaddock boundaries are always the reference; DAS outlines are never used to redraw paddocks.
2. **The paddock's own in-crop records** (`stubble_check`, all years, no DAS needed). Does the stubble crop match what was recorded growing that season?
3. **DAS harvest and hay-cut dates** (`harvest_check`, winter crops, 2021 onwards). Flags a standing crop recorded after harvest, or stubble recorded well before harvest.
4. **Crop stage plausibility.**
   - `stage_calendar` (all years): is the stage plausible for the month and cropping system? It comes from `flag_crop_stage_anomalies()`, as `implausible` or `unusual`; `stage_calendar_reason` says why.
   - `stage_timing` (winter crops, 2021 onwards): is the stage plausible for the number of days before DAS harvest? For example, `too_late` means sown or seedling only weeks before harvest, and `too_early` means ripening months before it.

DAS is itself a model. It's roughly 92-98% accurate on crop type, worse for oats, vetch and fallow, and it often confuses wheat with barley. Its harvest dates tend to run a few days late. **A conflict is a prompt to check, not proof the field record is wrong.**

## 1_paddock_location.csv

These paddocks disagree with DAS in at least half of 3+ seasons. That usually means the survey coordinate is in a neighbouring paddock (e.g. a farmhouse or roadside point), not repeated typos.

- `recorded_history` and `das_history`: crop by season, side by side ("2021_22"-style labels are summer seasons).
- `share_das_pasture`: a paddock that DAS calls pasture every year, while crops are recorded, points to a coordinate in a neighbouring pasture paddock.
- `coordinates`, `n_coordinates`, `map_link`: the survey points used, and a satellite view of the most-used one.

To review one, open the point in QGIS (or `map_link`) alongside ePaddock. If a neighbouring paddock's crop history matches `recorded_history` and is plausibly where the surveys were, add a row to `raw_data/survey_data/site_coordinate_corrections.csv`, with the evidence in `reason`.

Research stations and experimental plots (e.g. small trial plots) often disagree with DAS because DAS classifies whole paddocks. Treat these with caution.

## 2_crop_type.csv and 3_crop_stage.csv

Rows are grouped by paddock, so you can read one paddock's history at a time, in date order (`review_order`). The paddocks come in this order:
- paddocks with any `strong` row first;
- then winter-only paddocks, before the northern dual-cropping ones (`cropping_system` = `sorghum`, where most weak stage flags fall).

### The `evidence` column

| Value | Meaning | Usual cause |
|---|---|---|
| `strong` | Different crop group from DAS (e.g. wheat vs canola, crop vs pasture), or from the paddock's own in-crop record; a standing crop recorded after DAS harvest; or a calendar stage flag backed by another check on the same record | Entry error |
| `possible_next_door` | A crop-group conflict on an in-crop record in a winter when DAS says the usual paddock was canola or fallow | Surveyors sometimes used the next-door paddock when the usual one had thick canola or was fallow. The recorded crop is then probably right for what was surveyed. Low priority; don't "correct" it to the DAS crop |
| `weak` | Same crop group, different crop (e.g. wheat vs barley); a weaker harvest check; or a crop stage flagged by one check alone | Often DAS's own wheat/barley confusion. Calendar-only stage flags are mostly in the northern dual-cropping zones, where the month calendar is least certain |

### Other useful columns

- `in_crop_recorded`: crops recorded growing in that paddock-season, to compare with a stubble record.
- `stubble_is_next_crop = TRUE`: the stubble is labelled with the crop the paddock grew the *following* season. This is the most common stubble error: at a pre-sowing visit (mostly May-June), the crop field was filled in with the crop about to be sown. The likely fix is the previous crop (`in_crop_recorded`).
- `das_supports`: for stubble conflicts, which field record DAS agrees with (`stubble_record`, `in_crop_record` or `neither`).
- `das_season`, `das_crop`, `das_pred_prob`: the DAS season, crop and confidence the record was compared against.
- `removal_type`, `removal_date`, `days_from_removal`: DAS harvest or hay cut, and how many days before (negative) or after (positive) it the survey was.
- `longitude`, `latitude`, `map_link`: the survey's own GPS point, and a satellite view of it.

### Fixing records

Fix crop and stage errors at the source (ODK, MS Access or the CSV), not in these files. For a stage, check the paddock's other visits that season, which usually show where the stage sequence went wrong. Skip `possible_next_door` and most `weak` rows unless something else about them looks off. Weak rows make up most of file 3.

## Record decisions somewhere else

These CSVs are overwritten every run, so any notes typed into `review_status`/`review_notes` will be lost. Copy a file first (e.g. `2_crop_type_reviewed_<date>.csv`), or note decisions in the corrections file's `reason` column.
