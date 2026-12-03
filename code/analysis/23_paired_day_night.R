# =============================================================================
# 23  Day and night levels at the same ward location. Day and night must share
#     the room, site and intervention phase, and each must cover its complete
#     period.
# =============================================================================
source("code/helpers.R")
source("code/measurement_context.R")

sn <- read_csv(file.path(DATA_CLEAN,"space_noise.csv"), show_col_types=FALSE)
observations <- who_records(sn) %>% filter(metric == "LAeq", !is.na(reference_db))

cells <- observations %>% filter(comparison == "room and protocol matched", !is.na(unit_id)) %>%
  group_by(study_id, site_id, unit_id, room_type, intervention_id, intervention_phase, s_occupancy_raw, period) %>%
  filter(n() == 1L) %>% summarise(level = first(level), .groups = "drop") %>% pivot_wider(names_from = period, values_from = level)
if (!"day" %in% names(cells)) cells$day <- NA_real_
if (!"night" %in% names(cells)) cells$night <- NA_real_
cells <- cells %>% filter(is.finite(day), is.finite(night)) %>%
  mutate(night_excess_db = night - 30, day_minus_night_db = day - night)
write_out(cells, "23C_paired_night_deficit")
