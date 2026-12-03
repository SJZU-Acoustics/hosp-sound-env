# =============================================================================
# 18  Associations between noise and patient outcomes: each usable result as a
#     correlation equivalent, signed so that a positive value means a worse
#     outcome with more noise.
# =============================================================================
source("code/helpers.R")

eff <- read_csv(file.path(DATA_CLEAN,"effect_outcomes.csv"), show_col_types=FALSE) %>%
  filter(is.na(synthesis_exclude) | synthesis_exclude != "yes")

pat_all <- coded_association_effects(eff, "patient")
write_out(pat_all %>% count(src, name = "rows"), "18_patient_row_accounting")
pat <- pat_all %>% filter(is.finite(r_equiv), n > 3) %>% mutate(z = atanh(r_equiv), vz = 1 / (n - 3))
write_out(pat %>% select(study_id, effect_id, oc, design, assoc_exposure, n, r_equiv, src), "18_patient_effects_coded")
write_out(pat %>% select(study_id,oc,et,dir,n,r_equiv,src), "18_patient_effects_r")
