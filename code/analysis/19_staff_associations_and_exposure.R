# =============================================================================
# 19  A. Associations between noise and staff outcomes, as correlation
#        equivalents (positive: worse outcome with more noise).
#     B. Personal exposure of staff against the exposure action values of
#        European Directive 2003/10/EC (80 and 85 dB(A)).
# =============================================================================
source("code/helpers.R")

eff <- read_csv(file.path(DATA_CLEAN,"effect_outcomes.csv"), show_col_types=FALSE) %>%
  filter(is.na(synthesis_exclude) | synthesis_exclude != "yes")
pers <- read_csv(file.path(DATA_CLEAN,"personal_dose.csv"), show_col_types=FALSE)

# ---- A. staff associations ---------------------------------------------------------
stf_all <- coded_association_effects(eff, "staff")
write_out(stf_all %>% count(src, name = "rows"), "19A_staff_row_accounting")
stf <- stf_all %>% filter(is.finite(r_equiv), n > 3) %>% mutate(z = atanh(r_equiv), vz = 1 / (n - 3))
write_out(stf %>% select(study_id, effect_id, oc, design, assoc_exposure, n, r_equiv, src), "19A_staff_effects_coded")
write_out(stf %>% select(study_id,oc,et,dir,n,r_equiv,src), "19A_staff_effects_r")

# ---- B. exposure action values ----------------------------------------------------------
lp <- pers %>% mutate(lp=suppressWarnings(as.numeric(laeq_personal_db_mid))) %>%
  filter(laeq_personal_db_flag=="exact", is.finite(lp), lp>=20, lp<=130)
lex <- pers %>% mutate(lex=suppressWarnings(as.numeric(lex_8h_db_mid))) %>%
  filter(lex_8h_db_flag=="exact", is.finite(lex))
act <- tibble(
  metric=c("personal LAeq >= 80 dB (EU lower action value)",
           "personal LAeq >= 85 dB (EU upper action value)",
           "LEX,8h >= 80 dB", "LEX,8h >= 85 dB"),
  n_exceed=c(sum(lp$lp>=80), sum(lp$lp>=85), sum(lex$lex>=80), sum(lex$lex>=85)),
  n_total=c(nrow(lp), nrow(lp), nrow(lex), nrow(lex)),
  n_studies=c(n_distinct(lp$study_id), n_distinct(lp$study_id),
              n_distinct(lex$study_id), n_distinct(lex$study_id)),
  share=c(pct(mean(lp$lp>=80),1), pct(mean(lp$lp>=85),1),
          pct(mean(lex$lex>=80),1), pct(mean(lex$lex>=85),1)))
write_out(act,"19B_occupational_action_levels")
