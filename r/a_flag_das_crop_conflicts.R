# Helper (DAS-free): check each stubble record's crop against the crops the same paddock was recorded
# growing (in-crop stages) in the season that stubble belongs to. Uses only the field data, so it also
# covers years and paddocks DAS doesn't (e.g. pre-2018).
#
# "cereal_other" is a generic "cereal" label, so it matches any winter cereal (wheat, barley, oats,
# triticale) on either side, rather than counting as a crop-variety mismatch.
#
# Arguments:
#   surveys  survey records with paddock_id, season_type, das_season, stage_class, key (crop) and
#            crop_group columns (built inside flag_das_crop_conflicts())
#
# Returns surveys with three extra columns:
#   in_crop_recorded  "/"-separated crops recorded growing in that paddock-season (NA if none)
#   stubble_check     for stubble records with an in-crop record: "agree", "crop_variety" (same crop
#                     group, different crop, e.g. wheat vs barley) or "crop_group" (different group);
#                     NA otherwise
#   stubble_is_next_crop  TRUE where a conflicting stubble record carries the crop the paddock was
#                     recorded growing the FOLLOWING season -- the common stubble error: at a pre-sowing
#                     visit (mostly May-Jun, some Jan-Apr) the crop field is filled with the crop about
#                     to be sown, not the previous crop whose stubble it is (7 of 8 checkable May-Jun
#                     conflicts). The likely fix is relabelling to in_crop_recorded.
check_stubble_vs_in_crop <- function(surveys) {

  # Crops (and their groups) recorded at in-crop stages, per paddock-season (records with no season
  # are excluded, so their NA keys can't join to each other).
  in_crop <- surveys |>
    dplyr::filter(stage_class == "in_crop", !is.na(das_season)) |>
    dplyr::summarise(in_crop_recorded = paste(sort(unique(key)), collapse = "/"),
                     in_crop_groups   = paste(sort(unique(crop_group)), collapse = "/"),
                     .by = c(paddock_id, season_type, das_season))

  # The same table keyed to the PREVIOUS season, so each record can see the following season's crops
  # (winter "2021" -> "2022"; summer "2021_22" -> "2022_23").
  next_in_crop <- in_crop |>
    dplyr::mutate(start = as.integer(substr(das_season, 1, 4)) - 1L,
                  das_season = dplyr::if_else(season_type == "winter", as.character(start), sprintf("%d_%02d", start, (start + 1L) %% 100))) |>
    dplyr::select(paddock_id, season_type, das_season, next_in_crop = in_crop_recorded)

  surveys |>
    dplyr::left_join(in_crop, by = c("paddock_id", "season_type", "das_season")) |>
    dplyr::left_join(next_in_crop, by = c("paddock_id", "season_type", "das_season")) |>
    dplyr::mutate(
      # The in-crop crops and groups as character vectors, one per row.
      ic_keys   = strsplit(dplyr::coalesce(in_crop_recorded, ""), "/", fixed = TRUE),
      ic_groups = strsplit(dplyr::coalesce(in_crop_groups, ""), "/", fixed = TRUE),
      # Same crop, or a generic cereal_other on either side of a winter cereal.
      crop_match = purrr::pmap_lgl(list(key, crop_group, ic_keys, ic_groups), function(k, g, ks, gs) {
        # isTRUE() guards against a missing crop_group, which would otherwise stop || with an error.
        k %in% ks ||
          (k == "cereal_other" && "winter_cereals" %in% gs) ||
          ("cereal_other" %in% ks && isTRUE(g == "winter_cereals"))
      }),
      # Same crop group, different crop.
      group_match = purrr::map2_lgl(crop_group, ic_groups, ~ .x %in% .y),
      stubble_check = dplyr::case_when(
        stage_class != "stubble" | is.na(in_crop_recorded) ~ NA_character_,
        crop_match                                         ~ "agree",
        group_match                                        ~ "crop_variety",
        TRUE                                               ~ "crop_group"
      ),
      # Conflicting stubble labelled with the following season's crop (cereal_other matching any cereal).
      stubble_is_next_crop = stubble_check %in% c("crop_group", "crop_variety") &
        purrr::map2_lgl(key, next_in_crop, function(k, nx) {
          ks <- strsplit(dplyr::coalesce(nx, ""), "/", fixed = TRUE)[[1]]
          k %in% ks || (k == "cereal_other" && any(c("wheat", "barley", "oats", "triticale") %in% ks))
        })
    ) |>
    dplyr::select(-in_crop_groups, -next_in_crop, -ic_keys, -ic_groups, -crop_match, -group_match)
}


# Check field-recorded crop type and crop stage against DAS Grain Intel's satellite-derived crop type
# and harvest / hay-cut dates (load_das_paddock_attributes()), to find likely data-entry errors and
# survey points that have landed in the wrong paddock.
#
# Diagnostic-only, like flag_crop_stage_anomalies() and flag_paddock_conflicts(): it does not modify
# surveys_all, it returns rows worth a second look. DAS is itself a model (~92-98% crop-type accuracy,
# lower for oats, vetch and fallow; harvest dates skew late), so a conflict is a prompt to check, not
# proof the field record is wrong.
#
# 1. CROP CONFLICTS
#    Each structured survey is assigned the DAS season its recorded crop belongs to:
#      winter crops  in-crop stage (sown..ripening) in Apr-Dec -> that year's winter crop;
#                    stubble in Oct-Dec -> that year's, in Jan-Jun -> the previous year's (May-Jun
#                    stubble is still last year's crop; labelling it with the crop about to be sown
#                    is an error worth catching -- these records agree least with the field data's own
#                    in-crop records, ~58%)
#      summer crops  in-crop stage in Sep-Dec -> the season starting that year, Jan-May -> the season
#                    that started the previous year; stubble in Feb-Jul -> the previous year's season
#      pasture / bare soil  Jun-Oct only (when every winter paddock is either cropped or not)
#                    -> that year's winter crop, compared against DAS PASTURE / FALLOW
#    Surveys outside those windows, or with no DAS season (winter before 2018, summer before 2021/22),
#    aren't compared. Crops DAS doesn't classify (cereal_other, triticale, millet) are compared at the
#    crop_group level only (so a generic cereal_other matches DAS wheat, barley or oats); crops with
#    no clear DAS equivalent (legume_other, lucerne, safflower, oilseed_other, unknown) aren't compared.
#    conflict tiers (only where DAS's prediction probability >= min_pred_prob):
#      "crop_group"   different crop group (e.g. wheat vs canola, crop vs pasture) -- strong evidence
#      "crop_variety" same group, different crop (e.g. wheat vs barley) -- weak, as DAS itself mixes
#                     these up a few percent of the time
#
# 2. HARVEST CONFLICTS (winter crops, 2021 onwards)
#    "Removal date" is the earlier of DAS's harvest and hay-cut dates for that paddock's winter season.
#      "in_crop_after_harvest"  an in-crop stage recorded more than in_crop_tolerance_days after removal
#                               (strong: DAS dates mostly run late, so the true removal was earlier still)
#      "stubble_before_harvest" stubble recorded more than stubble_tolerance_days before removal (more
#                               lenient, since ~20% of DAS harvest dates are over 10 days late)
#      "stubble_no_harvest"     stubble recorded but DAS detected no harvest or cut, although it
#                               classified a crop there with confidence (weak: DAS misses ~4% of harvests)
#
# 3. PADDOCK SUMMARY
#    Per paddock, how often the recorded crop group disagreed with a confident DAS call. Paddocks that
#    disagree in most of 3+ seasons (likely_wrong_paddock) are more likely a coordinate problem (survey
#    point in a neighbouring paddock, often one DAS calls pasture every year) than repeated entry errors.
#
# 4. STUBBLE vs IN-CROP (field data only, all years -- check_stubble_vs_in_crop() above)
#    Each stubble record's crop against the crops recorded growing in the same paddock-season:
#    "crop_group" (strong) or "crop_variety" (weak). Where DAS is confident, das_supports says which
#    record it agrees with ("stubble_record", "in_crop_record" or "neither"). Overall stubble crop
#    types are about as reliable as in-crop ones (81% vs 79% DAS agreement), but cross-group stubble
#    conflicts are mostly the stubble record's fault (DAS sides with the in-crop record 10 of 11
#    times), typically a pre-sowing visit labelled with the crop about to be sown
#    (stubble_is_next_crop).
#
# 5. CROP STAGE
#    stage_calendar  flag_crop_stage_anomalies()'s month/cropping-system check, passed in as
#                    stage_anomalies: "implausible" (no precedent for that stage in that month) or
#                    "unusual"; all years, with its reason in stage_calendar_reason
#    stage_timing    winter in-crop stage against the DAS harvest date (2021 on; harvested, not hay-cut
#                    paddocks): "too_early" / "too_late" when the days before harvest fall outside that
#                    stage's window (stage_windows; just outside the 1st-99th percentile of records whose
#                    crop DAS confirms). Records already flagged in_crop_after_harvest aren't re-flagged.
#    Stages going backwards within a season (e.g. ripening then flowering) were checked and are rare
#    (6 of ~2,100 consecutive visit pairs), so aren't flagged separately.
#
# 6. REVIEW TABLES
#    Written as three CSVs, one per kind of fix, numbered in the order to work through them:
#      1_paddock_location.csv  one row per likely_wrong_paddock: recorded vs DAS crop history side by
#                              side, coordinates and a map link. Fix: one coordinate correction for the
#                              whole paddock. Its records' DAS-based flags (crop, harvest date, harvest
#                              window) are left out of files 2 and 3, since they compare against the
#                              wrong paddock's satellite data; field-only flags (stubble vs own in-crop
#                              record, calendar stage) don't depend on location and stay in.
#      2_crop_type.csv         records with a DAS crop conflict or a stubble vs in-crop conflict (and
#                              any stage flags on the same record). Fix: correct the crop at its source.
#      3_crop_stage.csv        records with only stage flags (calendar, harvest window, harvest date).
#    Each record appears in one file only. Files 2 and 3 are grouped by paddock (paddocks with any
#    strong row first, then winter-only paddocks before northern dual-cropping ones), then by date,
#    with a cropping_system column for filtering, and empty review_status/review_notes columns.
#    evidence:
#      "strong"              crop-group conflict (with DAS or with the paddock's own in-crop record),
#                            in-crop stage after harvest, or a calendar stage flag backed by another
#                            check on the same record (harvest window/date, crop or stubble conflict)
#      "possible_next_door"  a crop-group conflict on an in-crop record, in a paddock that is NOT
#                            likely_wrong_paddock, in a winter season DAS calls the usual paddock canola or
#                            fallow (winter only: the rates below are winter's, and DAS's summer
#                            fallow/pasture calls are less sure; in-crop only: a thick crop is no reason
#                            to move at stubble). Surveys were at times
#                            moved to the next-door paddock when the usual one carried a thick canola
#                            crop or was fallow; crop-group conflicts are ~3x as common under DAS canola
#                            (19%) as under wheat/barley (7%), and 52% under fallow. The recorded crop is
#                            then likely right for what was surveyed, so these are low priority and
#                            shouldn't be "corrected" to the DAS crop. (DAS can't say which neighbour was
#                            used: nearly every paddock has a neighbour growing any common crop.)
#      "weak"                crop-variety conflict (e.g. wheat vs barley), the weaker harvest checks, or
#                            a stage flagged by one check alone (calendar flags cluster in the northern
#                            dual-cropping zones, where that calendar is least certain)
#
# Arguments:
#   data                     surveys_all (traps/rapid rows used; MouseAlert observations ignored)
#   das_attributes           load_das_paddock_attributes() output
#   stage_anomalies          flag_crop_stage_anomalies() output (NULL to skip the calendar stage check)
#   min_pred_prob           DAS prediction probability below which its crop call isn't used (DAS's own
#                            guidance: > 0.5 high confidence, 0.4-0.5 moderate, < 0.4 low)
#   in_crop_tolerance_days   days after removal an in-crop stage is still accepted
#   stubble_tolerance_days   days before removal a stubble record is still accepted
#   output_dir               folder the three review CSVs are written to (NULL to skip). They hold
#                            DAS-derived values, which are licensed private and confidential, so the
#                            folder is git-ignored (except its README). Overwritten on every run -- keep
#                            review notes elsewhere.
#
# Returns a named list:
#   $comparisons        every compared survey record with its DAS attributes and crop_check (for
#                       agreement rates, e.g. by stage, region or data source)
#   $crop_conflicts     one row per flagged survey, with the recorded and DAS crop
#   $harvest_conflicts  one row per flagged survey, with the removal date and days from it
#   $stubble_conflicts  one row per stubble record disagreeing with its paddock-season's in-crop record
#   $stage_conflicts    one row per record with a calendar or harvest-window crop-stage flag
#   $paddock_summary    one row per compared paddock, worst first
#   $review_tables      the three review tables written to output_dir (paddock_location,
#                       crop_type, crop_stage)
flag_das_crop_conflicts <- function(data,
                                    das_attributes,
                                    stage_anomalies        = NULL,
                                    min_pred_prob          = 0.5,
                                    in_crop_tolerance_days = 7,
                                    stubble_tolerance_days = 14,
                                    output_dir             = "derived_data/data_checks") {

  # Field crop -> (winter/summer season, DAS crop class). das_crop NA = compare at crop_group level only.
  # "key" is crop_variety, or crop_group where varieties aren't recorded (cotton, pasture, bare soil).
  crop_lookup <- tibble::tribble(
    ~key,           ~season_type, ~das_crop_expected,
    "wheat",        "winter",     "WHEAT",
    "barley",       "winter",     "BARLEY",
    "oats",         "winter",     "OATS",
    "cereal_other", "winter",     NA,
    "triticale",    "winter",     NA,
    "canola",       "winter",     "CANOLA",
    "chickpea",     "winter",     "CHICKPEAS",
    "faba_bean",    "winter",     "FABA BEANS",
    "field_pea",    "winter",     "FIELD PEAS",
    "lentil",       "winter",     "LENTILS",
    "lupin",        "winter",     "LUPINS",
    "vetch",        "winter",     "VETCH",
    "pasture",      "winter",     "PASTURE",
    "bare_soil",    "winter",     "FALLOW",
    "sorghum",      "summer",     "SORGHUM",
    "maize",        "summer",     "CORN",
    "millet",       "summer",     NA,
    "soybean",      "summer",     "SOYBEANS",
    "sunflower",    "summer",     "SUNFLOWERS",
    "cotton",       "summer",     "COTTON"
  )

  # DAS crop class -> this project's crop_group vocabulary, for the group-level comparison.
  das_group <- c(
    "WHEAT" = "winter_cereals", "BARLEY" = "winter_cereals", "OATS" = "winter_cereals",
    "CANOLA" = "oilseeds", "SUNFLOWERS" = "oilseeds",
    "CHICKPEAS" = "legumes", "FABA BEANS" = "legumes", "FIELD PEAS" = "legumes", "LENTILS" = "legumes",
    "LUPINS" = "legumes", "VETCH" = "legumes", "MUNGBEANS" = "legumes", "PIGEONPEAS" = "legumes",
    "SOYBEANS" = "legumes",
    "CORN" = "summer_cereals", "SORGHUM" = "summer_cereals", "RICE" = "summer_cereals",
    "COTTON" = "cotton", "PASTURE" = "pasture", "FALLOW" = "bare_soil"
  )

  # Stages when the crop is still standing in the paddock.
  in_crop_stages <- c("sown", "seedling", "vegetative", "flowering", "ripening")

  # Plausible days before DAS harvest for each winter in-crop stage: just outside the 1st-99th
  # percentile of records whose crop DAS confirms (harvested, not hay-cut, paddocks, 2021-2025),
  # e.g. seedling 124-217 days before harvest, ripening 0-90. DAS harvest dates run a few days late,
  # which the margins absorb. Flowering and ripening have no lower bound here: a record at or just
  # after harvest is the harvest check's job (in_crop_after_harvest, with its own tolerance).
  stage_windows <- tibble::tribble(
    ~crop_stage,  ~min_days, ~max_days,
    "sown",        70,        230,
    "seedling",    100,       230,
    "vegetative",  30,        220,
    "flowering",   -Inf,      165,
    "ripening",    -Inf,      100
  )

  # Month/cropping-system stage anomalies (flag_crop_stage_anomalies()), one per survey key, worst first.
  # That function returns no paddock_id, so it's matched on site, subsite, date (trap night), crop and stage.
  anomaly_keys <- if (is.null(stage_anomalies)) {
    tibble::tibble(site_name = character(), subsite_name = character(), survey_date = as.Date(character()),
                   crop_variety = character(), crop_stage = character(), stage_calendar = character(), stage_calendar_reason = character())
  } else {
    stage_anomalies |>
      dplyr::arrange(match(severity, c("implausible", "unusual"))) |>
      dplyr::distinct(site_name, subsite_name, survey_date, crop_variety, crop_stage, .keep_all = TRUE) |>
      dplyr::select(site_name, subsite_name, survey_date, crop_variety, crop_stage,
                    stage_calendar = severity, stage_calendar_reason = reason)
  }

  # Structured surveys with a paddock, date and usable crop record; one row per distinct survey record.
  surveys <- data |>
    dplyr::filter(data_type %in% c("traps", "rapid"), !is.na(paddock_id), !is.na(survey_date)) |>
    # Calendar stage anomalies, attached while trap rows are still one per night (that's how they're dated).
    dplyr::left_join(anomaly_keys, by = c("site_name", "subsite_name", "survey_date", "crop_variety", "crop_stage")) |>
    # Trap rows are one per night; date each by its session's first night so a session counts once.
    dplyr::mutate(survey_date = dplyr::if_else(data_type == "traps", dplyr::coalesce(session_start_date, survey_date), survey_date)) |>
    # Within a session, keep the night with the worst calendar anomaly (if any) when collapsing nights.
    dplyr::arrange(match(stage_calendar, c("implausible", "unusual"))) |>
    # longitude/latitude are the survey's own GPS point (not the paddock centroid), for checking placement.
    dplyr::distinct(paddock_id, survey_date, data_type, data_source, project, site_name, subsite_name,
                    state, ae_zone, cropping_system, longitude, latitude, crop_group, crop_variety, crop_stage, .keep_all = TRUE) |>
    dplyr::select(paddock_id, survey_date, data_type, data_source, project, site_name, subsite_name,
                  state, ae_zone, cropping_system, longitude, latitude, crop_group, crop_variety, crop_stage,
                  stage_calendar, stage_calendar_reason) |>
    dplyr::mutate(
      # Lookup key: the variety where recorded, else the group (cotton/pasture/bare_soil have no variety).
      key = dplyr::coalesce(crop_variety, crop_group),
      # Calendar month and year of the survey, for the season windows.
      month = as.integer(format(survey_date, "%m")),
      year  = as.integer(format(survey_date, "%Y")),
      # Stage collapsed to in-crop / stubble / none.
      stage_class = dplyr::case_when(crop_stage %in% in_crop_stages ~ "in_crop",
                                     crop_stage == "stubble"        ~ "stubble",
                                     TRUE                           ~ "none")
    ) |>
    # Crops not in the lookup (e.g. legume_other, unknown) are kept for the calendar check, with no season.
    dplyr::left_join(crop_lookup, by = "key")

  # Assign each survey the DAS season its recorded crop belongs to (NA = not comparable); see header.
  surveys <- surveys |>
    dplyr::mutate(
      # Summer seasons are labelled "YYYY_YY" by the year they start in (e.g. "2021_22"), as DAS does.
      das_season = dplyr::case_when(
        # Winter crops standing in the paddock: the same calendar year.
        season_type == "winter" & stage_class == "in_crop" & month %in% 4:12                 ~ as.character(year),
        # Winter stubble after a spring harvest: same year if Oct-Dec, previous year if Jan-Jun.
        season_type == "winter" & stage_class == "stubble" & month %in% 10:12                ~ as.character(year),
        season_type == "winter" & stage_class == "stubble" & month %in% 1:6                  ~ as.character(year - 1),
        # Pasture / bare soil: only mid-season, when cropped vs uncropped is unambiguous.
        key %in% c("pasture", "bare_soil") & month %in% 6:10                                 ~ as.character(year),
        # Summer crops standing: season started this year (Sep-Dec) or last year (Jan-May).
        season_type == "summer" & stage_class == "in_crop" & month %in% 9:12                 ~ sprintf("%d_%02d", year, (year + 1) %% 100),
        season_type == "summer" & stage_class == "in_crop" & month %in% 1:5                  ~ sprintf("%d_%02d", year - 1, year %% 100),
        # Summer stubble after an autumn harvest: the season that started last year.
        season_type == "summer" & stage_class == "stubble" & month %in% 2:7                  ~ sprintf("%d_%02d", year - 1, year %% 100),
        TRUE ~ NA_character_
      )
    ) |>
    # Stubble crop vs the paddock-season's own in-crop record (field data only, all years). Records with
    # no season (das_season NA) stay in, so calendar stage anomalies still reach the review table; they
    # simply get no DAS or stubble comparison.
    check_stubble_vs_in_crop()

  # DAS crop class -> field crop key, to tell whether DAS agrees with a paddock's in-crop record.
  das_to_key <- stats::setNames(crop_lookup$key, crop_lookup$das_crop_expected)[!is.na(crop_lookup$das_crop_expected)]

  # Attach the matched DAS polygon's attributes for that season; records DAS doesn't cover are kept
  # (crop_check "no_das") so the field-only stubble check still reaches them.
  checked <- surveys |>
    dplyr::left_join(das_attributes, by = c("paddock_id", "season_type", "das_season")) |>
    # Plausible days-before-harvest window for the record's stage (winter in-crop stages only).
    dplyr::left_join(stage_windows, by = "crop_stage") |>
    dplyr::mutate(
      # DAS crop translated to this project's crop_group vocabulary.
      das_crop_group = unname(das_group[das_crop]),
      # Classify each comparison; DAS calls below min_pred_prob (or missing) are not used.
      crop_check = dplyr::case_when(
        is.na(das_id)                                                          ~ "no_das",
        is.na(das_crop) | is.na(das_pred_prob) | das_pred_prob < min_pred_prob ~ "das_uncertain",
        crop_group != das_crop_group                                           ~ "crop_group",
        !is.na(das_crop_expected) & das_crop != das_crop_expected              ~ "crop_variety",
        TRUE                                                                   ~ "agree"
      ),
      # Earlier of DAS's harvest and hay-cut dates (winter seasons from 2021 only; NA otherwise).
      removal_date = pmin(das_harvest_date, das_cut_date, na.rm = TRUE),
      # Which of the two the removal date is.
      removal_type = dplyr::case_when(is.na(removal_date)                                 ~ NA_character_,
                                      !is.na(das_cut_date) & removal_date == das_cut_date ~ "hay_cut",
                                      TRUE                                                ~ "harvest"),
      # Days from removal to the survey; positive = surveyed after removal.
      days_from_removal = as.integer(survey_date - removal_date),
      # Harvest-timing check, only for winter crop records with a stage, in seasons DAS dates (2021 on).
      harvest_check = dplyr::case_when(
        season_type != "winter" | !stage_class %in% c("in_crop", "stubble") | das_season < "2021"      ~ NA_character_,
        stage_class == "in_crop" & !is.na(removal_date) & days_from_removal >  in_crop_tolerance_days ~ "in_crop_after_harvest",
        stage_class == "stubble" & !is.na(removal_date) & days_from_removal < -stubble_tolerance_days ~ "stubble_before_harvest",
        # No harvest or cut although DAS confidently saw a crop (not pasture/fallow) there.
        stage_class == "stubble" & is.na(removal_date) & !das_crop %in% c("PASTURE", "FALLOW") &
          !is.na(das_pred_prob) & das_pred_prob >= min_pred_prob                                    ~ "stubble_no_harvest",
        TRUE ~ NA_character_
      ),
      # Stage timing against DAS harvest (harvested, not hay-cut, winter in-crop records not already
      # flagged as after harvest): "too_early" = recorded more days before harvest than the stage's
      # window allows (e.g. ripening 4 months out), "too_late" = fewer (e.g. seedling a month out).
      stage_timing = dplyr::case_when(
        season_type != "winter" | stage_class != "in_crop" | removal_type %in% "hay_cut" |
          is.na(das_harvest_date) | is.na(min_days) | harvest_check %in% "in_crop_after_harvest" ~ NA_character_,
        -days_from_removal > max_days                                                          ~ "too_early",
        -days_from_removal < min_days                                                          ~ "too_late",
        TRUE ~ NA_character_
      ),
      # Does a confident DAS crop match any crop recorded growing that season? (cereal_other in-crop
      # records match any DAS winter cereal.)
      das_matches_in_crop = purrr::map2_lgl(das_crop, in_crop_recorded, function(d, ic) {
        ks <- strsplit(dplyr::coalesce(ic, ""), "/", fixed = TRUE)[[1]]
        !is.na(d) && (isTRUE(das_to_key[d] %in% ks) || (isTRUE(das_group[d] == "winter_cereals") && "cereal_other" %in% ks))
      }),
      # For stubble/in-crop disagreements, which field record a confident DAS call sides with.
      das_supports = dplyr::case_when(
        !stubble_check %in% c("crop_group", "crop_variety")   ~ NA_character_,
        crop_check %in% c("no_das", "das_uncertain")           ~ NA_character_,
        crop_check == "agree"                                  ~ "stubble_record",
        das_matches_in_crop                                    ~ "in_crop_record",
        TRUE                                                   ~ "neither"
      )
    )

  # Records with a DAS match, for the DAS-based checks and agreement rates.
  compared <- dplyr::filter(checked, crop_check != "no_das")

  # 1. Crop conflicts: the flagged rows, strongest tier first.
  crop_conflicts <- compared |>
    dplyr::filter(crop_check %in% c("crop_group", "crop_variety")) |>
    dplyr::mutate(crop_check = factor(crop_check, levels = c("crop_group", "crop_variety"))) |>
    dplyr::arrange(crop_check, paddock_id, survey_date) |>
    dplyr::select(crop_check, paddock_id, site_name, subsite_name, state, ae_zone, data_type, data_source,
                  survey_date, crop_group, crop_variety, crop_stage, das_season, das_crop, das_pred_prob, iou)

  # 2. Harvest conflicts: the flagged rows (harvest_check computed above), strongest tier first.
  harvest_conflicts <- compared |>
    dplyr::filter(!is.na(harvest_check)) |>
    dplyr::mutate(harvest_check = factor(harvest_check, levels = c("in_crop_after_harvest", "stubble_before_harvest", "stubble_no_harvest"))) |>
    dplyr::arrange(harvest_check, paddock_id, survey_date) |>
    dplyr::select(harvest_check, paddock_id, site_name, subsite_name, state, ae_zone, data_type, data_source,
                  survey_date, crop_variety, crop_stage, das_season, das_crop, removal_type, removal_date, days_from_removal)

  # 4. Stubble conflicts: stubble records disagreeing with the paddock-season's own in-crop record (all years).
  stubble_conflicts <- checked |>
    dplyr::filter(stubble_check %in% c("crop_group", "crop_variety")) |>
    dplyr::mutate(stubble_check = factor(stubble_check, levels = c("crop_group", "crop_variety"))) |>
    dplyr::arrange(stubble_check, paddock_id, survey_date) |>
    dplyr::select(stubble_check, paddock_id, site_name, subsite_name, state, ae_zone, data_type, data_source,
                  survey_date, crop_variety, crop_group, in_crop_recorded, stubble_is_next_crop, das_season, das_crop, das_supports)

  # 5. Stage conflicts: crop stage implausible for the month (calendar) or for the DAS harvest date (timing).
  stage_conflicts <- checked |>
    dplyr::filter(!is.na(stage_calendar) | !is.na(stage_timing)) |>
    dplyr::arrange(match(stage_calendar, c("implausible", "unusual")), paddock_id, survey_date) |>
    dplyr::select(stage_calendar, stage_timing, paddock_id, site_name, subsite_name, state, ae_zone, data_type,
                  data_source, survey_date, crop_variety, crop_stage, das_season, removal_date, days_from_removal,
                  stage_calendar_reason)

  # 3. Paddock summary over confident comparisons, one per paddock x season (repeat visits counted once).
  paddock_summary <- compared |>
    dplyr::filter(crop_check != "das_uncertain") |>
    dplyr::distinct(paddock_id, site_name, season_type, das_season, crop_check, das_crop) |>
    dplyr::summarise(
      site_names        = paste(sort(unique(site_name)), collapse = "; "),
      n_seasons         = dplyr::n_distinct(season_type, das_season),
      n_group_conflict  = dplyr::n_distinct(paste(season_type, das_season)[crop_check == "crop_group"]),
      n_agree           = dplyr::n_distinct(paste(season_type, das_season)[crop_check == "agree"]),
      # Share of seasons DAS called pasture or fallow (high values point to a neighbouring pasture paddock).
      share_das_pasture = mean(das_crop %in% c("PASTURE", "FALLOW")),
      .by = paddock_id
    ) |>
    dplyr::mutate(
      share_group_conflict = n_group_conflict / n_seasons,
      likely_wrong_paddock = n_seasons >= 3 & share_group_conflict >= 0.5
    ) |>
    dplyr::arrange(dplyr::desc(likely_wrong_paddock), dplyr::desc(share_group_conflict), dplyr::desc(n_seasons))

  # 6. Review tables, split by the fix each issue needs (see header).

  # Paddocks whose survey point is likely in the wrong paddock.
  wrong_ids <- paddock_summary$paddock_id[paddock_summary$likely_wrong_paddock]

  # 6a. Paddock location: one row per likely-wrong paddock, with the recorded and DAS crop histories
  # side by side, since the decision (a coordinate correction) is made for the whole paddock.
  # Recorded crops per season ("/" where visits differ) and the DAS crop for that season.
  season_history <- compared |>
    dplyr::filter(paddock_id %in% wrong_ids) |>
    dplyr::summarise(recorded = paste(sort(unique(key)), collapse = "/"),
                     das      = dplyr::first(tolower(das_crop)),
                     .by = c(paddock_id, season_type, das_season)) |>
    dplyr::arrange(paddock_id, season_type, das_season) |>
    dplyr::summarise(recorded_history = paste(das_season, recorded, collapse = " | "),
                     das_history      = paste(das_season, dplyr::coalesce(das, "-"), collapse = " | "),
                     .by = paddock_id)
  # Each paddock's most-used survey point, for its satellite-view link.
  main_point <- checked |>
    dplyr::filter(paddock_id %in% wrong_ids) |>
    dplyr::count(paddock_id, longitude, latitude) |>
    dplyr::slice_max(n, n = 1, with_ties = FALSE, by = paddock_id) |>
    dplyr::transmute(paddock_id, map_link = sprintf("https://www.google.com/maps/@%.6f,%.6f,700m/data=!3m1!1e3", latitude, longitude))
  # Survey coordinates, sources and dates per paddock, over all its records.
  paddock_points <- checked |>
    dplyr::filter(paddock_id %in% wrong_ids) |>
    dplyr::summarise(subsite_names   = paste(sort(unique(subsite_name)), collapse = "; "),
                     data_sources    = paste(sort(unique(data_source)), collapse = "; "),
                     first_survey    = min(survey_date),
                     last_survey     = max(survey_date),
                     n_coordinates   = dplyr::n_distinct(longitude, latitude),
                     coordinates     = paste(unique(sprintf("%.6f, %.6f", latitude, longitude)), collapse = "; "),
                     state           = dplyr::first(state),
                     ae_zone         = dplyr::first(ae_zone),
                     cropping_system = dplyr::first(cropping_system),
                     .by = paddock_id) |>
    dplyr::left_join(main_point, by = "paddock_id")
  paddock_location <- paddock_summary |>
    dplyr::filter(likely_wrong_paddock) |>
    dplyr::left_join(paddock_points, by = "paddock_id") |>
    dplyr::left_join(season_history, by = "paddock_id") |>
    dplyr::mutate(review_order  = dplyr::row_number(),
                  review_status = NA_character_,
                  review_notes  = NA_character_) |>
    dplyr::select(review_order, paddock_id, site_names, subsite_names, state, ae_zone, cropping_system,
                  n_seasons, n_group_conflict, n_agree, share_group_conflict, share_das_pasture,
                  recorded_history, das_history, first_survey, last_survey, data_sources,
                  n_coordinates, coordinates, map_link, review_status, review_notes)

  # Record-level flags for files 2 and 3. In likely-wrong paddocks the DAS-based flags (crop, harvest
  # date, harvest window) compare against the wrong paddock's satellite data, so they're dropped there
  # (file 1 covers them); the field-only flags (stubble vs own in-crop record, calendar stage) don't
  # depend on location and are kept.
  flagged <- checked |>
    dplyr::left_join(paddock_summary |> dplyr::select(paddock_id, n_seasons, share_group_conflict, share_das_pasture),
                     by = "paddock_id") |>
    dplyr::mutate(
      # Record is in a paddock reviewed in file 1.
      in_wrong_paddock = paddock_id %in% wrong_ids,
      # DAS-based flags blanked there (they compare against the wrong paddock's satellite data).
      crop_check    = dplyr::if_else(in_wrong_paddock, NA_character_, crop_check),
      harvest_check = dplyr::if_else(in_wrong_paddock, NA_character_, harvest_check),
      stage_timing  = dplyr::if_else(in_wrong_paddock, NA_character_, stage_timing),
      # Record has a crop-type conflict (DAS crop, or stubble vs its own season's in-crop record).
      crop_flag  = crop_check %in% c("crop_group", "crop_variety") | stubble_check %in% c("crop_group", "crop_variety"),
      # Record has a crop-stage flag (calendar, harvest window or harvest date).
      stage_flag = !is.na(stage_calendar) | !is.na(stage_timing) | !is.na(harvest_check)
    ) |>
    dplyr::filter(crop_flag | stage_flag) |>
    dplyr::mutate(
      # Strength of evidence for the row (see header). A stubble record of a different crop group from
      # its own season's in-crop record is strong whatever DAS says (no reason to survey next door at
      # stubble). A calendar stage flag is strong only when another check on the same record agrees
      # (harvest window, harvest date, crop or stubble conflict): on its own it is weak, since the
      # calendar is least certain in the northern dual-cropping zones, where most of its flags fall. An
      # occasional DAS crop-group conflict while the usual paddock was canola or fallow is a
      # "possible_next_door" survey, not strong evidence of an error.
      evidence = dplyr::case_when(
        stubble_check %in% "crop_group"                                                        ~ "strong",
        !is.na(stage_calendar) & (!is.na(stage_timing) | !is.na(harvest_check) | crop_flag)   ~ "strong",
        crop_check %in% "crop_group" & season_type == "winter" & stage_class == "in_crop" &
          das_crop %in% c("CANOLA", "FALLOW")                                                  ~ "possible_next_door",
        crop_check %in% "crop_group" | harvest_check %in% "in_crop_after_harvest"              ~ "strong",
        TRUE                                                                                   ~ "weak"
      ),
      # Each record goes to one file, by its main issue; its other flags stay visible there.
      issue = dplyr::if_else(crop_flag, "crop_type", "crop_stage"),
      # Satellite-view link for the survey point (opens in a browser; nothing is sent until clicked).
      map_link = sprintf("https://www.google.com/maps/@%.6f,%.6f,700m/data=!3m1!1e3", latitude, longitude),
      # Empty columns for the reviewer's decision and notes.
      review_status = NA_character_,
      review_notes  = NA_character_
    ) |>
    # Paddock priority: paddocks with any strong row first; then winter-only paddocks before the
    # northern dual-cropping ones (where most weak calendar flags fall); then paddock, then date.
    dplyr::mutate(paddock_priority = dplyr::if_else(any(evidence == "strong"), 1L, 2L),
                  .by = c(issue, paddock_id)) |>
    dplyr::arrange(issue, paddock_priority, cropping_system != "winter_cereal", paddock_id, survey_date) |>
    dplyr::mutate(review_order = dplyr::row_number(), .by = issue)

  # Columns shared by files 2 and 3.
  record_cols <- c("review_order", "evidence", "paddock_id", "site_name", "subsite_name", "state", "ae_zone",
                   "cropping_system", "data_type", "data_source", "survey_date", "crop_group", "crop_variety",
                   "crop_stage", "in_crop_recorded")
  review_cols <- c("longitude", "latitude", "map_link", "review_status", "review_notes")

  # 6b. Crop type: DAS crop conflicts and stubble vs in-crop conflicts (plus any stage flags on them).
  crop_type <- flagged |>
    dplyr::filter(issue == "crop_type") |>
    dplyr::select(dplyr::all_of(record_cols), das_season, das_crop, das_pred_prob, crop_check, stubble_check,
                  stubble_is_next_crop, das_supports, n_seasons, share_group_conflict, share_das_pasture,
                  stage_calendar, stage_timing, harvest_check, iou, dplyr::all_of(review_cols))

  # 6c. Crop stage: calendar, harvest-window and harvest-date flags on records with no crop conflict.
  crop_stage <- flagged |>
    dplyr::filter(issue == "crop_stage") |>
    dplyr::select(dplyr::all_of(record_cols), stage_calendar, stage_calendar_reason, stage_timing, harvest_check,
                  das_season, das_crop, removal_type, removal_date, days_from_removal, dplyr::all_of(review_cols))

  review_tables <- list(paddock_location = paddock_location, crop_type = crop_type, crop_stage = crop_stage)

  # Write the three files, numbered in the order to work through them (skipped when output_dir is NULL).
  if (!is.null(output_dir)) {
    dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
    utils::write.csv(paddock_location, file.path(output_dir, "1_paddock_location.csv"), row.names = FALSE, na = "")
    utils::write.csv(crop_type,        file.path(output_dir, "2_crop_type.csv"),        row.names = FALSE, na = "")
    utils::write.csv(crop_stage,       file.path(output_dir, "3_crop_stage.csv"),       row.names = FALSE, na = "")
  }

  # Brief console summary of the checks.
  message(nrow(compared), " survey records compared with DAS (",
          round(100 * mean(compared$crop_check[compared$crop_check != "das_uncertain"] == "agree")),
          "% agree where DAS is confident); ",
          sum(crop_conflicts$crop_check == "crop_group"), " crop-group and ",
          sum(crop_conflicts$crop_check == "crop_variety"), " crop-variety conflicts; ",
          nrow(harvest_conflicts), " harvest-timing conflicts; ",
          sum(stubble_conflicts$stubble_check == "crop_group"), " crop-group and ",
          sum(stubble_conflicts$stubble_check == "crop_variety"), " crop-variety stubble vs in-crop conflicts (all years); ",
          sum(!is.na(stage_conflicts$stage_calendar)), " calendar and ",
          sum(!is.na(stage_conflicts$stage_timing)), " harvest-window crop-stage conflicts; ",
          sum(paddock_summary$likely_wrong_paddock), " paddocks likely mismatched.")

  list(comparisons       = compared,
       crop_conflicts    = crop_conflicts,
       harvest_conflicts = harvest_conflicts,
       stubble_conflicts = stubble_conflicts,
       stage_conflicts   = stage_conflicts,
       paddock_summary   = paddock_summary,
       review_tables     = review_tables)
}
