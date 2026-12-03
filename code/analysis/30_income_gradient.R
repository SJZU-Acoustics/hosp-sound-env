# =============================================================================
# 30  Report-median verified LAeq by country income group, for reports from a
#     single country.
# =============================================================================
source("code/helpers.R")

sn  <- read_csv(file.path(DATA_CLEAN, "space_noise.csv"),     show_col_types = FALSE, guess_max = 20000)
sm  <- read_csv(file.path(DATA_CLEAN, "study_master.csv"),    show_col_types = FALSE)

LOW  <- c("Democratic Republic of Congo","Syria","Rwanda")
LMIC <- c("India","Egypt","Lebanon","Pakistan","Kenya","Jordan","Bangladesh","Nigeria","Sri Lanka","Philippines","Vietnam","Palestine")
UMIC <- c("China","Turkey","Brazil","Mexico","Colombia","Iran","Iraq","South Africa","Indonesia","Albania")
income <- function(c) dplyr::case_when(c %in% c(LOW, LMIC) ~ "Low or lower-middle", c %in% UMIC ~ "Upper-middle",
                                       c == "unknown" | str_detect(c, ";") ~ NA_character_, TRUE ~ "High")
grp_map <- c(patient_room="Patient/Ward", ward="Patient/Ward", step_down_unit="Patient/Ward",
  icu="Critical care", nicu="Critical care", picu="Critical care", incubator="Critical care",
  operating_room="Operating/Procedure", recovery="Operating/Procedure", pacu="Operating/Procedure",
  ed="Emergency/Ambulatory", clinic="Emergency/Ambulatory", waiting_area="Emergency/Ambulatory",
  corridor="Public/Transition", lobby="Public/Transition", transport="Public/Transition", nursing_station="Public/Transition",
  pharmacy="Support")
sp <- sn %>% mutate(laeq = suppressWarnings(as.numeric(laeq_db_mid))) %>%
  filter(laeq_db_flag == "exact", is.finite(laeq), laeq >= 20, laeq <= 130) %>%
  mutate(group = unname(ifelse(unit_type_norm %in% names(grp_map), grp_map[unit_type_norm], "Other"))) %>%
  left_join(sm %>% transmute(study_id, year = year_num, income = income(country), country), by = "study_id")

# median within report and space group, then within report
su <- sp %>% group_by(study_id, group, income, year) %>% summarise(laeq = median(laeq), n = n(), .groups = "drop") %>%
  filter(!is.na(income)) %>% mutate(income = factor(income, levels = c("High", "Upper-middle", "Low or lower-middle")))
st <- su %>% group_by(study_id, income, year) %>% summarise(laeq = median(laeq), .groups = "drop")
inc_tab <- st %>% group_by(income) %>% summarise(studies = n(), median = median(laeq), q1 = quantile(laeq, .25), q3 = quantile(laeq, .75))
write_out(inc_tab, "30_income_gradient")
