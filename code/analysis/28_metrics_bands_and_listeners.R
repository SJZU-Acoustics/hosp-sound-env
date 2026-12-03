# =============================================================================
# 28  Metrics other than LAeq, levels by frequency band, and records of how
#     listeners judged the sound.
#     Differences between two metrics (LAmax minus LAeq, L10 minus L90) are
#     taken within one measurement: same location, period and conditions.
# =============================================================================
source("code/helpers.R")
source("code/measurement_context.R")
s <- read_csv(file.path(DATA_CLEAN, "space_noise.csv"), show_col_types = FALSE)
s <- read_context(s) %>% mutate(space_group = coalesce(unname(measurement_space_groups[unit_type_norm]), "Other"))
metrics <- c("laeq", "lamax", "lapeak", "lcpeak", "l1", "l5", "l10", "l50", "l90", "l95", "l99")
values <- map_dfr(metrics, function(m) {
  s %>% filter(.data[[paste0(m, "_db_flag")]] == "exact",
               m != "laeq" | strict_laeq) %>%
    transmute(study_id, obs_id, space_group, metric = m, db = .data[[paste0(m, "_db_mid")]]) %>%
    filter(is.finite(db))
})
pairs <- bind_rows(
  s %>% filter(strict_laeq, paired_maximum, laeq_db_mid >= 20, lamax_db_mid <= 140,
               lamax_db_mid >= laeq_db_mid) %>%
    transmute(study_id, obs_id, space_group, metric = "LAmax_minus_LAeq", db = lamax_db_mid - laeq_db_mid),
  s %>% filter(paired_percentiles, l10_db_mid >= l90_db_mid) %>%
    transmute(study_id, obs_id, space_group, metric = "L10_minus_L90", db = l10_db_mid - l90_db_mid))
describe <- function(d) {
  bind_rows(d, mutate(d, space_group = "All")) %>% group_by(space_group, metric) %>%
    summarise(observations = n(), reports = n_distinct(study_id), median_db = median(db),
      q1_db = quantile(db, .25), q3_db = quantile(db, .75), .groups = "drop")
}
write_out(describe(bind_rows(values, pairs)), "28_metric_summary")
write_out(pairs, "28_same_window_pairs")
spectra <- read_csv(file.path(DATA_CLEAN, "spectral_evidence.csv"), col_types = cols(.default = col_character()))
band_values <- spectra %>% filter(band_points != "[]") %>%
  mutate(points = map(band_points, function(x) {
    a <- jsonlite::fromJSON(x)
    tibble(hz = a[, 1], level_as_reported = a[, 2])
  })) %>% select(-band_points) %>% unnest(points)
write_out(band_values, "28_band_levels")
perception <- read_csv(file.path(DATA_CLEAN, "perception_evidence.csv"), col_types = cols(.default = col_character()))
write_out(perception %>% group_by(method) %>% summarise(records = n(), reports = n_distinct(study_id),
  .groups = "drop"), "28_perception_inventory")
write_out(perception %>% filter(theme == "True") %>%
  select(study_id, obs_id, data_source, population, outcome, measure, result, page, locator), "28_extracted_themes")
domain_records <- perception %>% filter(!is.na(questionnaire_domain))
write_out(domain_records %>% select(questionnaire_domain, study_id, obs_id, population, measure,
    acoustic_exposure, outcome, value, unit, result, page, locator), "28_questionnaire_domains")
# one example record for each questionnaire domain shown in the Supplementary Information
examples <- tribble(~obs_id, ~domain,
  "05561/effect_outcomes/eff_acoustic_score_patient", "satisfaction",
  "05561/effect_outcomes/eff_acoustic_score_staff", "satisfaction",
  "05561/effect_outcomes/eff_acoustic_score_visitor", "satisfaction",
  "09063/effect_outcomes/event-score-1", "noisiness",
  "09063/effect_outcomes/event-score-5", "noisiness",
  "10102/effect_outcomes/10102-NAS-extremely-high", "annoyance",
  "06483/effect_outcomes/effect-team-comms", "communication",
  "05758/effect_outcomes/05758-noise-disruption", "sleep disturbance",
  "06483/effect_outcomes/effect_outcomes#1", "work interference")
write_out(inner_join(examples, perception, by = "obs_id") %>%
  select(domain, study_id, obs_id, population, measure, acoustic_exposure, value, unit, result, locator),
  "28_questionnaire_examples")
