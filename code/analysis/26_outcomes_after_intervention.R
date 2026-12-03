# =============================================================================
# 26  Outcomes after noise-reducing interventions.
#     Results: outcome comparisons of an intervention or quieter condition
#     against its comparison, in reports whose intervention is a built-
#     environment measure, a behavioural measure, a personal device or a
#     combined programme; patients and staff; at least five participants.
#     A change within one arm of a controlled study is not used where the
#     report also gives a comparison with a control.
#     Effect: correlation equivalent from the two-sided p value and the sample
#     size, signed by the coded direction (positive: more favourable under the
#     intervention or quieter condition).
#     Pooling: Fisher z, results nested in reports, cluster-robust inference by
#     report; all outcomes, by outcome category, by intervention category and
#     by design. Small-study effects: precision-effect test under the same
#     model. The pools are repeated without the journal that contributes most
#     reports.
# =============================================================================
source("code/helpers.R")
suppressMessages({library(metafor); library(clubSandwich)})

eff <- read_csv(file.path(DATA_CLEAN, "effect_outcomes.csv"), show_col_types = FALSE, guess_max = 20000)
fam <- intervention_families()
FAMILIES <- c("acoustic_treatment", "behavioural_protocol", "device_ppe", "multicomponent_bundle")

io <- eff %>% filter(io_comparison == "noise_reduction") %>%
  inner_join(fam %>% filter(family %in% FAMILIES), by = "study_id") %>%
  mutate(n = suppressWarnings(as.numeric(n_sample_num)), p = suppressWarnings(as.numeric(p_value)),
         op = replace_na(p_operator, ""), oc = str_to_lower(replace_na(outcome_category_norm, "unknown")),
         design = ifelse(study_design_norm == "rct", "randomised", "non-randomised")) %>%
  filter(population_norm %in% c("patient", "staff"), is.finite(n), n >= 5)
has_comparator <- io %>% group_by(study_id) %>% summarise(cmp = any(io_contrast_kind %in% c("between_arm", "pre_post")), .groups = "drop")
io <- io %>% left_join(has_comparator, by = "study_id") %>% filter(!(io_contrast_kind == "within_arm_change" & cmp))

io <- io %>% mutate(sgn = case_when(io_direction == "better" ~ 1, io_direction == "worse" ~ -1, TRUE ~ 0))
io <- bind_cols(io, signed_r_equiv(io$p, io$op, io$n, io$sgn, io$io_direction == "no_difference"))
acct <- io %>% count(population_norm, status, name = "rows") %>% arrange(population_norm, desc(rows))
write_out(acct, "26_row_accounting")

d <- io %>% filter(is.finite(r_equiv), n > 3) %>% mutate(z = atanh(r_equiv), vz = 1 / (n - 3), row = row_number())
write_out(d %>% select(study_id, effect_id, population_norm, oc, family, design, io_contrast_kind, io_direction, n, p, op, status, r_equiv),
          "26_intervention_outcome_effects")

pool <- function(x) {
  if (n_distinct(x$study_id) < 4) return(tibble())
  fit <- tryCatch(rma.mv(z, vz, random = ~ 1 | study_id / row, data = x, method = "REML"), error = function(e) NULL)
  if (is.null(fit)) return(tibble())
  rb <- robust(fit, cluster = x$study_id, clubSandwich = TRUE)
  per <- x %>% group_by(study_id) %>% summarise(m = mean(z), .groups = "drop")
  tibble(reports = n_distinct(x$study_id), rows = nrow(x), r = tanh(as.numeric(rb$b)), ci_low = tanh(rb$ci.lb),
         ci_high = tanh(rb$ci.ub), p = rb$pval, reports_favourable = sum(per$m > 0), reports_unfavourable = sum(per$m < 0))
}
strata <- function(x, var, label) {
  out <- x %>% group_split(.data[[var]]) %>% map_dfr(~ pool(.x) %>% mutate(stratum = as.character(.x[[var]][1])))
  if (nrow(out)) out <- out %>% mutate(q = p.adjust(p, "BH"), by = label)
  out
}
res <- map_dfr(c("patient", "staff"), function(pp) {
  x <- d %>% filter(population_norm == pp)
  bind_rows(pool(x) %>% mutate(stratum = "overall", by = "overall"),
            strata(x, "oc", "outcome family"), strata(x, "family", "intervention family"), strata(x, "design", "design")) %>%
    mutate(population = pp, .before = 1)
}) %>% relocate(by, stratum, .after = population)
write_out(res, "26_intervention_outcomes_pooled")

# randomised trials alone, by outcome family (patients)
rct <- d %>% filter(population_norm == "patient", design == "randomised")
res_rct <- bind_rows(pool(rct) %>% mutate(stratum = "overall"), strata(rct, "oc", "outcome family")) %>% select(-any_of("by"))
write_out(res_rct, "26_intervention_outcomes_randomised")

# small-study effects: precision-effect test, patients
pet <- function(x, label) {
  fit <- tryCatch(rma.mv(z, vz, mods = ~ sqrt(vz), random = ~ 1 | study_id / row, data = x, method = "REML"), error = function(e) NULL)
  if (is.null(fit)) return(tibble())
  rb <- robust(fit, cluster = x$study_id, clubSandwich = TRUE)
  tibble(set = label, reports = n_distinct(x$study_id), slope = rb$b[2], slope_p = rb$pval[2],
         r_at_zero_se = tanh(rb$b[1]), ci_low = tanh(rb$ci.lb[1]), ci_high = tanh(rb$ci.ub[1]))
}
pat <- d %>% filter(population_norm == "patient")
sse <- bind_rows(pet(pat, "patients, all designs"), pet(pat %>% filter(design == "randomised"), "patients, randomised"),
                 pet(pat %>% filter(design != "randomised"), "patients, non-randomised"))
write_out(sse, "26_small_study_effects")

# one journal contributes a large share of the reports: repeat the pools without it, for
# patient outcomes and for the changes in sound level of module 15
sm <- read_csv(file.path(DATA_CLEAN, "study_master.csv"), show_col_types = FALSE) %>% select(study_id, journal)
pj <- pat %>% left_join(sm, by = "study_id")
top <- pj %>% distinct(study_id, journal) %>% count(journal, sort = TRUE) %>% slice(1)
out_j <- pj %>% filter(is.na(journal) | journal != top$journal)
conc <- bind_rows(
  pool(pj) %>% mutate(set = "outcomes, all reports"),
  pool(out_j) %>% mutate(set = "outcomes, largest journal left out"),
  out_j %>% group_split(oc) %>% map_dfr(~ pool(.x) %>% mutate(set = paste0("outcomes, largest journal left out: ", .x$oc[1])))) %>%
  transmute(set, k = reports, estimate = r, ci_low, ci_high, unit = "r")
lev <- read_csv(file.path(OUT_DIR, "15A_intervention_effects_full.csv"), show_col_types = FALSE) %>% left_join(sm, by = "study_id")
lp <- function(x, lab) { f <- rma(yi, vi, data = x, method = "DL"); tibble(set = lab, k = f$k, estimate = as.numeric(f$b), ci_low = f$ci.lb, ci_high = f$ci.ub, unit = "dB") }
conc <- bind_rows(conc, lp(lev, "level change, all studies"), lp(lev %>% filter(is.na(journal) | journal != top$journal), "level change, largest journal left out"))
conc <- conc %>% mutate(largest_journal = top$journal, reports_in_it = top$n)
write_out(conc, "26_concentration_check")
