# =============================================================================
# 25  Associations between noise and outcomes, with the report as the unit of
#     inference. One report contributes several results, which are not
#     independent. Results are nested in reports in a three-level random-effects
#     model on Fisher z, and confidence intervals and tests use cluster-robust
#     variance with a small-sample correction, clustered by report.
#     Estimated for all outcomes and for outcome categories with at least four
#     reports, for patients and for staff; Benjamini-Hochberg q across the
#     categories of one population.
# =============================================================================
source("code/helpers.R")
suppressMessages({library(metafor); library(clubSandwich)})

pool_reports <- function(x) {
  if (n_distinct(x$study_id) < 4) return(tibble())
  fit <- tryCatch(rma.mv(z, vz, random = ~ 1 | study_id / row, data = x, method = "REML"), error = function(e) NULL)
  if (is.null(fit)) return(tibble())
  rb <- robust(fit, cluster = x$study_id, clubSandwich = TRUE)
  tibble(reports = n_distinct(x$study_id), rows = nrow(x),
         r = tanh(as.numeric(rb$b)), ci_low = tanh(rb$ci.lb), ci_high = tanh(rb$ci.ub), p = rb$pval,
         sigma_between = sqrt(fit$sigma2[1]), sigma_within = sqrt(fit$sigma2[2]))
}
by_family <- function(file, population) {
  f <- file.path(OUT_DIR, file)
  d <- read_csv(f, show_col_types = FALSE) %>%
    mutate(z = atanh(r_equiv), vz = 1 / (n - 3), row = row_number()) %>% filter(is.finite(z), is.finite(vz), vz > 0)
  fam <- d %>% group_split(oc) %>% map_dfr(~ pool_reports(.x) %>% mutate(stratum = .x$oc[1]))
  if (nrow(fam)) fam <- fam %>% mutate(q = p.adjust(p, "BH"))
  bind_rows(pool_reports(d) %>% mutate(stratum = "overall"), fam) %>% mutate(population = population, .before = 1)
}
res <- bind_rows(by_family("18_patient_effects_r.csv", "patient"), by_family("19A_staff_effects_r.csv", "staff")) %>%
  relocate(stratum, .after = population)
write_out(res, "25_outcome_associations_report_level")

# Sensitivity: noise measured by instrument only; by study design; small-study effects
# (precision-effect test); and without the journal that contributes most reports.
# In the precision-effect row, p is the p value of the slope.
sens_one <- function(file, population) {
  f <- file.path(OUT_DIR, file); if (!file.exists(f)) return(tibble())
  d <- read_csv(f, show_col_types = FALSE) %>% mutate(z = atanh(r_equiv), vz = 1 / (n - 3), row = row_number()) %>% filter(is.finite(z), vz > 0)
  sm <- read_csv(file.path(DATA_CLEAN, "study_master.csv"), show_col_types = FALSE) %>% select(study_id, journal)
  d <- d %>% left_join(sm, by = "study_id")
  top <- d %>% distinct(study_id, journal) %>% count(journal, sort = TRUE) %>% slice(1)
  pet <- tryCatch({
    fit <- rma.mv(z, vz, mods = ~ sqrt(vz), random = ~ 1 | study_id / row, data = d, method = "REML")
    rb <- robust(fit, cluster = d$study_id, clubSandwich = TRUE)
    tibble(set = "precision-effect test: r at zero standard error", reports = n_distinct(d$study_id), rows = nrow(d),
           r = tanh(rb$b[1]), ci_low = tanh(rb$ci.lb[1]), ci_high = tanh(rb$ci.ub[1]), p = rb$pval[2])
  }, error = function(e) tibble())
  bind_rows(
    pool_reports(d) %>% mutate(set = "all"),
    pool_reports(d %>% filter(assoc_exposure == "measured")) %>% mutate(set = "noise measured by instrument"),
    pool_reports(d %>% filter(assoc_exposure == "perceived")) %>% mutate(set = "noise as perceived"),
    d %>% group_split(design) %>% map_dfr(~ pool_reports(.x) %>% mutate(set = paste("design:", .x$design[1]))),
    pool_reports(d %>% filter(is.na(journal) | journal != top$journal)) %>% mutate(set = sprintf("without %s (%d reports)", top$journal, top$n)),
    pet) %>% select(-any_of(c("sigma_between", "sigma_within"))) %>% mutate(population = population, .before = 1) %>% relocate(set, .after = population)
}
sens <- bind_rows(sens_one("18_patient_effects_coded.csv", "patient"), sens_one("19A_staff_effects_coded.csv", "staff"))
write_out(sens, "25_association_sensitivity")
