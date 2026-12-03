# Measurement conditions of each observation, and the comparison with the
# reference values of the WHO Guidelines for Community Noise.
context_path <- file.path(DATA_CLEAN, "measurement_context.csv")

read_context <- function(space) {
  context <- read_csv(context_path, show_col_types = FALSE,
                      col_types = cols(study_id = col_character(), obs_id = col_character()))
  stopifnot(!anyDuplicated(context[c("study_id", "obs_id")]),
            nrow(anti_join(space, context, by = c("study_id", "obs_id"))) == 0)
  left_join(space, context, by = c("study_id", "obs_id"), relationship = "one-to-one")
}

# One row per level that can be set against a reference: verified LAeq, and
# night-time LAmax. Ward rooms: 30 dB LAeq and 40 dB LAmax. Rooms in which
# patients are treated or observed: 35 dB LAeq, with no averaging period.
# A ward observation is "room and protocol matched" when it covers the complete
# 16-hour day and evening or eight-hour night (and, for a maximum, when Fast
# time weighting is documented).
who_records <- function(space) {
  d <- read_context(space)
  metrics <- bind_rows(
    d %>% filter(strict_laeq, laeq_db_flag == "exact", between(laeq_db_mid, 20, 130)) %>%
      mutate(metric = "LAeq", level = laeq_db_mid),
    d %>% filter(s_period_norm == "night", lamax_db_flag == "exact", between(lamax_db_mid, 20, 140)) %>%
      mutate(metric = "LAmax", level = lamax_db_mid))
  metrics %>% mutate(period = coalesce(s_period_norm, "unspecified"),
    reference_db = case_when(who_setting == "ward_room" & metric == "LAeq" ~ 30,
                             who_setting == "ward_room" & metric == "LAmax" ~ 40,
                             who_setting == "treatment_observation" & metric == "LAeq" ~ 35),
    comparison = case_when(is.na(reference_db) ~ "no corresponding reference",
                           who_setting == "treatment_observation" ~ "room matched; no specified time base",
                           full_window & (metric == "LAeq" | fast_maximum) ~ "room and protocol matched",
                           TRUE ~ "reference value only"))
}

who_summary <- function(d) {
  d %>% summarise(n = n(), reports = n_distinct(study_id), above = sum(level > reference_db),
                  percent_above = 100 * above / n, median_db = median(level),
                  median_excess_db = median(level - reference_db), .groups = "drop")
}

# Groups of functional units used where metrics other than LAeq are summarised.
measurement_space_groups <- c(patient_room = "Patient/Ward", ward = "Patient/Ward",
  step_down_unit = "Patient/Ward", icu = "Critical Care", nicu = "Critical Care",
  picu = "Critical Care", incubator = "Critical Care", operating_room = "Operating/Procedure",
  recovery = "Operating/Procedure", pacu = "Operating/Procedure", ed = "Emergency/Ambulatory",
  clinic = "Emergency/Ambulatory", waiting_area = "Emergency/Ambulatory",
  corridor = "Public/Transition", lobby = "Public/Transition", transport = "Public/Transition",
  nursing_station = "Public/Transition", pharmacy = "Support Services")
