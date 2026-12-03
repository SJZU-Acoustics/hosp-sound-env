# =============================================================================
# 04  Personal sound exposure of staff by department: median and quartiles of
#     printed personal LAeq.
# =============================================================================
source("code/helpers.R")

personal <- read_csv(file.path(DATA_CLEAN, "personal_dose.csv"), show_col_types = FALSE)

norm_text <- function(x) {
  x <- str_to_lower(str_trim(replace_na(as.character(x), "")))
  x <- str_replace_all(x, "[_/]+", " "); x <- str_replace_all(x, "[^a-z0-9\\s]+", " ")
  str_trim(str_replace_all(x, "\\s+", " "))
}
map_dept <- function(v) {
  t <- norm_text(v)
  dplyr::case_when(
    t == "" ~ "unknown",
    str_detect(t, "\\bor\\b") | str_detect(t, "operating") | str_detect(t, "surgery") ~ "operating_room",
    str_detect(t, "nicu|picu|cicu|icu|critical care|intensive care|neonat") ~ "critical_care",
    str_detect(t, "\\bed\\b|emergency") ~ "emergency",
    str_detect(t, "pacu|recovery") ~ "pacu_recovery",
    str_detect(t, "transport|ambulance|helicopter|aircraft") ~ "transport",
    str_detect(t, "obstetric|maternity|labor|delivery") ~ "obstetrics",
    str_detect(t, "ward|inpatient|medical|internal medicine|patient") ~ "ward_general",
    TRUE ~ "other_department")
}

# Measurements of one hour or less at 100 dB or more are single tasks and are
# not exposures over a working period.
pe <- personal %>%
  mutate(lp = suppressWarnings(as.numeric(laeq_personal_db_mid)),
         dur = suppressWarnings(as.numeric(exposure_duration_h_num))) %>%
  filter(is.finite(lp), lp >= 20, lp <= 130) %>%
  mutate(task_excl = is.finite(dur) & dur <= 1 & lp >= 100) %>%
  filter(!task_excl) %>%
  mutate(department_group = map_dept(department)) %>%
  filter(laeq_personal_db_flag == "exact")

by_department <- pe %>%
  group_by(department_group) %>%
  summarise(n = n(), n_studies = n_distinct(study_id),
            laeq_median = median(lp), laeq_q1 = quantile(lp,.25), laeq_q3 = quantile(lp,.75),
            .groups = "drop") %>% arrange(desc(laeq_median))
write_out(by_department, "04_personal_dose_by_department")
