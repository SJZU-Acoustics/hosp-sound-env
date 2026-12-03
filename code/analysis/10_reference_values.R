# =============================================================================
# 10  Sound levels against the reference values of the WHO Guidelines for
#     Community Noise, by room type and measurement period.
# =============================================================================
source("code/helpers.R")
source("code/measurement_context.R")

sn <- read_csv(file.path(DATA_CLEAN, "space_noise.csv"), show_col_types = FALSE)

records <- who_records(sn)
write_out(records %>% select(study_id, obs_id, unit_type, room_type, period, metric, level, who_setting,
  comparison, reference_db), "10A_reference_observations")
exceed <- records %>% filter(!is.na(reference_db)) %>%
  group_by(who_setting, metric, period, reference_db, comparison) %>% who_summary()
write_out(exceed, "10A_who_exceedance")
