# =============================================================================
# 03  Change in sound level after noise-reducing interventions.
#     For each report, the difference between the mean printed central level
#     with and without the intervention, with its variance from the spread and
#     number of observations in each phase. Reports need at least two
#     observations in each phase. Pooled by DerSimonian-Laird, with other
#     estimators and by intervention category.
# =============================================================================
source("code/helpers.R")
suppressMessages(library(metafor))

sn <- read_csv(file.path(DATA_CLEAN, "space_noise.csv"), show_col_types = FALSE)

norm_text <- function(x) {
  x <- str_to_lower(replace_na(as.character(x), ""))
  x <- str_replace_all(x, "[_/]+", " ")
  x <- str_replace_all(x, "[^a-z0-9\\s]+", " ")
  str_trim(str_replace_all(x, "\\s+", " "))
}
POST_RX <- "post|after|intervention|treated|non talking|with quiet|post reconstruction|post renovation"
BASE_RX <- "baseline|pre|before|control|background|talking|pre study|pre reconstruction|pre renovation"

# phase of each observation: baseline first, then post where its terms occur
simplify_phase <- function(phase, iid) {
  txt <- paste(norm_text(phase), "|", norm_text(iid))
  out <- rep("other", length(txt))
  out[str_detect(txt, BASE_RX)] <- "baseline"
  out[str_detect(txt, POST_RX)]  <- "post"
  out
}

df_all <- sn %>%
  mutate(laeq = suppressWarnings(as.numeric(laeq_db_mid))) %>%
  filter(is.finite(laeq), laeq >= 20, laeq <= 130) %>%
  mutate(phase_simple = simplify_phase(intervention_phase, intervention_id)) %>%
  filter(phase_simple %in% c("baseline", "post"))
df <- df_all %>% filter(contrast_flag(.) == "exact")

# ---- intervention category per report; reports without an intervention are left out ---
fam <- intervention_families()
drop_ids <- fam$study_id[fam$family == "not_intervention"]
df <- df %>% filter(!study_id %in% drop_ids); df_all <- df_all %>% filter(!study_id %in% drop_ids)
type_map <- df %>% distinct(study_id) %>% arrange(study_id) %>%
  left_join(fam %>% rename(intervention_type = family), by = "study_id") %>%
  mutate(intervention_type = replace_na(intervention_type, "unspecified"))

# ---- report-level change ------------------------------------------------------------------
change_by_report <- function(d) {
  d %>% group_by(study_id, phase_simple) %>%
    summarise(cnt = n(), m = mean(laeq), s = sd(laeq), .groups = "drop") %>%
    pivot_wider(names_from = phase_simple, values_from = c(cnt, m, s)) %>%
    filter(cnt_baseline > 1, cnt_post > 1, s_baseline > 0, s_post > 0,
           is.finite(m_post), is.finite(m_baseline)) %>%
    mutate(yi = m_post - m_baseline,
           vi = pmax(s_baseline^2 / cnt_baseline + s_post^2 / cnt_post, 1e-8))
}
coarse <- change_by_report(df) %>% left_join(type_map, by = "study_id")

# ---- with graph-read and derived levels admitted -----------------------------------------
coarse_sens <- change_by_report(df_all)
sens_pool <- dl_pool(coarse_sens$yi, coarse_sens$vi) %>% mutate(stratum = "exact_plus_flagged")
write_out(sens_pool, "03_coarse_pool_sensitivity")

# ---- estimators ---------------------------------------------------------------------------------
est_sens <- map_dfr(c("DL","REML","PM"), function(m) {
  fit <- rma(yi = coarse$yi, vi = coarse$vi, method = m)
  tibble(estimator = m, pooled = round(as.numeric(fit$b),2),
         ci = sprintf("%.2f to %.2f", fit$ci.lb, fit$ci.ub),
         tau2 = round(fit$tau2,2), i2 = round(fit$I2,1))
})
write_out(est_sens, "03_coarse_estimator_sensitivity")

# ---- by intervention category (at least three reports) ---------------------------------------
subg <- coarse %>% group_by(intervention_type) %>%
  group_modify(~ { p <- dl_pool(.x$yi, .x$vi); if (is.null(p)||p$k<3) tibble() else p }) %>%
  ungroup() %>% arrange(pooled)
write_out(subg, "03_coarse_subgroup_by_type")
