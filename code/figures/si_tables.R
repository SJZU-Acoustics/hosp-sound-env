# =============================================================================
# Supplementary Tables S2-S18 -- table bodies written to output/tables/ from
# the analysis outputs, with the tabulated values saved in
# output/source-data/si_*.csv. Captions and table environments are in the
# Supplementary Information source. No number is typed by hand.
# =============================================================================
source("code/si_helpers.R")

CODE_DIR <- "code/figures/text"
sm <- read_csv(file.path(DATA_CLEAN, "study_master.csv"), show_col_types = FALSE,
               col_types = cols(.default = col_character()))

UNIT_FULL <- c(UNIT_LABELS, icu = "Intensive care unit", nicu = "Neonatal intensive care unit",
               pacu = "Post-anaesthesia care unit")
UNIT_FULL <- UNIT_FULL[!duplicated(names(UNIT_FULL), fromLast = TRUE)]

# ---- S2: income group -----------------------------------------------------------
source("code/income_groups.R")
inc_n <- sm %>%
  mutate(group = case_when(country == "unknown" ~ "Country not stated",
                           TRUE ~ map_income(str_split_fixed(country, "; ", 2)[, 1]))) %>%
  count(group, name = "reports")
stopifnot(sum(inc_n$reports) == 686)
# both countries of every two-country report fall in the same income group
two <- sm %>% filter(str_detect(country, ";")) %>% pull(country) %>% str_split("; ")
stopifnot(all(vapply(two, function(x) n_distinct(map_income(x)) == 1, logical(1))))
grad <- eo("30_income_gradient")
low_n <- sum(inc_n$reports[inc_n$group %in% c("Lower middle income", "Low income")])
s2 <- tibble(
  group = c("High income", "Upper-middle income", "Lower-middle and low income", "Country not stated"),
  reports = c(inc_n$reports[inc_n$group == "High income"],
              inc_n$reports[inc_n$group == "Upper middle income"], low_n,
              inc_n$reports[inc_n$group == "Country not stated"]),
  reports_with_laeq = c(grad$studies, NA),
  median = c(grad$median, NA), q1 = c(grad$q1, NA), q3 = c(grad$q3, NA))
src(s2, "income_group")
emit(row(s2$group, sprintf("%s (%s)", big(s2$reports), pct(s2$reports, 686)),
         ifelse(is.na(s2$reports_with_laeq), "--", big(s2$reports_with_laeq)),
         num(s2$median, 1), ifelse(is.na(s2$q1), "--", sprintf("%s to %s", num(s2$q1, 1), num(s2$q3, 1)))),
     "si_income_group")
INCOME_SPLIT <- c(lower_middle = inc_n$reports[inc_n$group == "Lower middle income"],
                  low = inc_n$reports[inc_n$group == "Low income"])

# ---- S3: pooled levels under alternative selections --------------------------------
p_strict  <- eo("02_space_pooled_by_unit")
p_printed <- eo("02_space_pooled_by_unit_printed_central")
occ <- eo("17A_occupancy_sensitivity")
pool_rows <- function(d) {
  d <- d %>% arrange(desc(pooled))
  row(paste0("\\quad ", UNIT_FULL[d$unit]), d$k, est_ci(d$pooled, d$ci_low, d$ci_high, 1),
      if ("pi_low" %in% names(d)) ci(d$pi_low, d$pi_high, 1) else "--")
}
stopifnot(all(c(p_strict$unit, p_printed$unit, occ$unit) %in% names(UNIT_FULL)))
s3 <- bind_rows(
  p_strict  %>% transmute(selection = "Verified LAeq", unit, k, pooled, ci_low, ci_high, pi_low, pi_high),
  p_printed %>% transmute(selection = "Any printed central level", unit, k, pooled, ci_low, ci_high, pi_low, pi_high),
  occ %>% filter(condition != "all") %>%
    transmute(selection = recode(condition, exclude_unoccupied = "Verified LAeq, unoccupied rooms excluded",
                                 occupied_only = "Verified LAeq, rooms stated to be occupied"),
              unit, k, pooled, ci_low, ci_high))
src(s3 %>% mutate(unit = UNIT_FULL[unit]), "pooled_level_selections")
emit(c(head_row("Verified $L_{\\mathrm{Aeq}}$ (primary analysis)", 4), pool_rows(p_strict),
       "\\addlinespace", head_row("Any printed central level", 4), pool_rows(p_printed),
       "\\addlinespace", head_row("Verified $L_{\\mathrm{Aeq}}$, unoccupied rooms excluded", 4),
       pool_rows(occ %>% filter(condition == "exclude_unoccupied")),
       "\\addlinespace", head_row("Verified $L_{\\mathrm{Aeq}}$, rooms stated to be occupied", 4),
       pool_rows(occ %>% filter(condition == "occupied_only"))),
     "si_pooled_level_selections")

# ---- S4: joint mixed model ---------------------------------------------------------
co  <- eo("27_model_coefficients")
ms  <- eo("27_model_samples")
sup <- eo("27_joint_factor_support")
jm  <- co %>% filter(model == "joint")
ym  <- co %>% filter(model == "same_sample_year")
jget <- function(term) { r <- jm[jm$term == term, ]; stopifnot(nrow(r) == 1); est_ci(r$estimate, r$ci_low, r$ci_high) }
yget <- function(term) { r <- ym[ym$term == term, ]; if (nrow(r) == 0) "--" else est_ci(r$estimate, r$ci_low, r$ci_high) }
sget <- function(factor_, value) { r <- sup[sup$factor == factor_ & sup$value == value, ]
  stopifnot(nrow(r) == 1); c(big(r$observations), big(r$reports)) }
jn <- ms[ms$model == "joint", ]
unit_terms <- jm %>% filter(str_starts(term, "unit")) %>% mutate(u = str_remove(term, "^unit")) %>%
  arrange(desc(estimate))
stopifnot(all(unit_terms$u %in% names(UNIT_FULL)))
fac_row <- function(label, factor_, value, term) {
  s <- sget(factor_, value)
  row(paste0("\\quad ", label), s[1], s[2], "--", if (is.null(term)) "Reference" else jget(term))
}
s4_rows <- c(
  row("Intercept", big(jn$observations), big(jn$reports), yget("(Intercept)"), jget("(Intercept)")),
  row("Publication year, per decade", big(jn$observations), big(jn$reports), yget("decade"), jget("decade")),
  "\\addlinespace", head_row("Functional unit", 5),
  fac_row("Patient room", "unit", "patient_room", NULL),
  vapply(seq_len(nrow(unit_terms)), function(i)
    fac_row(UNIT_FULL[unit_terms$u[i]], "unit", unit_terms$u[i], unit_terms$term[i]), character(1)),
  "\\addlinespace", head_row("Monitoring method", 5),
  fac_row("Continuous monitoring", "method", "continuous", NULL),
  fac_row("Spot or intermittent sampling", "method", "spot", "methodspot"),
  "\\addlinespace", head_row("Room occupancy", 5),
  fac_row("Occupied", "occupancy", "occupied", NULL),
  fac_row("Unoccupied", "occupancy", "unoccupied", "occupancyunoccupied"),
  "\\addlinespace", head_row("Country income group", 5),
  fac_row("High income", "income", "High income", NULL),
  fac_row("Upper-middle income", "income", "Upper middle income", "incomeUpper middle income"),
  fac_row("Lower-middle income", "income", "Lower middle income", "incomeLower middle income"),
  "\\midrule",
  row("\\multicolumn{3}{@{}l}{Standard deviation between reports, dB}",
      num(ms$between_report_sd[ms$model == "same_sample_year"]), num(jn$between_report_sd)),
  row("\\multicolumn{3}{@{}l}{Residual standard deviation within reports, dB}",
      num(ms$residual_sd[ms$model == "same_sample_year"]), num(jn$residual_sd)))
emit(s4_rows, "si_joint_model")
src(bind_rows(ym, jm) %>% select(model, term, estimate, ci_low, ci_high, p) %>%
      mutate(model = recode(model, same_sample_year = "publication year only", joint = "jointly adjusted")),
    "joint_model")
VAR_REDUCTION <- 1 - (jn$between_report_sd / ms$between_report_sd[ms$model == "same_sample_year"])^2

# ---- S5: WHO reference comparisons ---------------------------------------------------
who <- eo("10A_who_exceedance")
obs <- eo("10A_reference_observations")
pair <- eo("23C_paired_night_deficit")
tot <- function(d) d %>% summarise(n = n(), reports = n_distinct(study_id), above = sum(level > reference_db),
                                   median_db = median(level), median_excess_db = median(level - reference_db))
to_row <- function(label, d, medians = TRUE)
  row(label, big(d$n), big(d$reports), sprintf("%s (%s)", big(d$above), pct(d$above, d$n)),
      if (medians) num(d$median_db, 2) else "--", if (medians) num(d$median_excess_db, 2) else "--")
PERIOD <- c("24h" = "24 hours", day = "Day", evening = "Evening", night = "Night",
            other = "Other period", unknown = "Period not stated")
who_rows <- function(setting, metric_, comparison_, periods, labels = PERIOD[periods]) {
  vapply(seq_along(periods), function(i) {
    r <- who %>% filter(who_setting == setting, metric == metric_, comparison == comparison_, period == periods[i])
    stopifnot(nrow(r) == 1)
    to_row(paste0("\\quad ", labels[i]), r)
  }, character(1))
}
ward_matched <- obs %>% filter(who_setting == "ward_room", metric == "LAeq", comparison == "room and protocol matched")
treat_all    <- obs %>% filter(who_setting == "treatment_observation", metric == "LAeq")
stopifnot(nrow(ward_matched) == 104, n_distinct(ward_matched$study_id) == 11, nrow(treat_all) == 1610)
night57 <- ward_matched %>% filter(period == "night")
NIGHT_REF <- c(n = nrow(night57), above40 = sum(night57$level > 40), above45 = sum(night57$level > 45))
pair_sum <- tibble(n = nrow(pair), reports = n_distinct(pair$study_id), above = sum(pair$night > 30),
                   median_db = median(pair$night), median_excess_db = median(pair$night_excess_db))
PAIR_DAY_MINUS_NIGHT <- median(pair$day_minus_night_db)
s5_rows <- c(
  head_row("Ward rooms, $L_{\\mathrm{Aeq}}$ against 30 dB(A), complete averaging window", 6),
  who_rows("ward_room", "LAeq", "room and protocol matched",
           c("day", "night"), c("Day and evening, 16 hours", "Night, 8 hours")),
  to_row("\\quad Both periods", tot(ward_matched), medians = FALSE),
  to_row("\\quad Night, at locations with a paired day value", pair_sum),
  "\\addlinespace",
  head_row("Ward rooms, $L_{\\mathrm{Aeq}}$ against 30 dB(A), other averaging windows", 6),
  who_rows("ward_room", "LAeq", "reference value only",
           c("24h", "day", "evening", "night", "unknown")),
  "\\addlinespace",
  head_row("Ward rooms, night-time maximum level against 40 dB(A)", 6),
  who_rows("ward_room", "LAmax", "room and protocol matched", "night",
           "Night, 8 hours, Fast time weighting"),
  who_rows("ward_room", "LAmax", "reference value only", "night", "Night, other window or time weighting"),
  "\\addlinespace",
  head_row("Rooms where patients are treated or observed, $L_{\\mathrm{Aeq}}$ against 35 dB(A)", 6),
  who_rows("treatment_observation", "LAeq", "room matched; no specified time base",
           c("24h", "day", "evening", "night", "other", "unknown")),
  to_row("\\quad All periods", tot(treat_all)))
emit(s5_rows, "si_who_reference_comparisons")
src(bind_rows(who %>% select(who_setting, metric, period, reference_db, comparison, n, reports, above,
                             median_db, median_excess_db),
              tot(ward_matched) %>% mutate(who_setting = "ward_room", metric = "LAeq", period = "day or night",
                                           reference_db = 30, comparison = "room and protocol matched"),
              pair_sum %>% mutate(who_setting = "ward_room", metric = "LAeq", period = "night, paired locations",
                                  reference_db = 30, comparison = "room and protocol matched"),
              tot(treat_all) %>% mutate(who_setting = "treatment_observation", metric = "LAeq", period = "all",
                                        reference_db = 35, comparison = "room matched; no specified time base")),
    "who_reference_comparisons")

# ---- S6: time-trend specifications ---------------------------------------------------
slope <- function(model_, term_ = "decade") { r <- co %>% filter(model == model_, term == term_); stopifnot(nrow(r) == 1); r }
smp   <- function(model_) { r <- ms %>% filter(model == model_); stopifnot(nrow(r) == 1); r }
trend_row <- function(label, model_, adjust) {
  r <- slope(model_); s <- smp(model_)
  row(label, adjust, big(s$observations), big(s$reports), sprintf("%d--%d", s$first_year, s$last_year),
      est_ci(r$estimate, r$ci_low, r$ci_high), pval(r$p))
}
base_adj <- "Unit, method, occupancy, income"
s6_rows <- c(
  head_row("All reports with verified $L_{\\mathrm{Aeq}}$", 7),
  trend_row("\\quad Report medians, linear regression", "all_report_medians", "None"),
  "\\addlinespace", head_row("Observations with unit, method, occupancy and income known", 7),
  trend_row("\\quad Publication year only", "same_sample_year", "None"),
  trend_row("\\quad Jointly adjusted", "joint", base_adj),
  "\\addlinespace", head_row("Instrument class identified", 7),
  trend_row("\\quad Without instrument class", "instrument_without", "Unit, method, income"),
  trend_row("\\quad With instrument class", "instrument_with", "Unit, method, income, class"),
  "\\addlinespace", head_row("Microphone position classified", 7),
  trend_row("\\quad Without position", "position_without", base_adj),
  trend_row("\\quad With position", "position_with", paste0(base_adj, ", position")),
  "\\addlinespace", head_row("Integration time identified", 7),
  trend_row("\\quad Without integration time", "integration_without", base_adj),
  trend_row("\\quad With integration time", "integration_with", paste0(base_adj, ", integration time")),
  "\\addlinespace", head_row("Total monitoring duration identified", 7),
  trend_row("\\quad Without monitoring duration", "duration_without", "Unit, method, income"),
  trend_row("\\quad With monitoring duration", "duration_with", "Unit, method, income, duration"),
  "\\addlinespace", head_row("Year of measurement stated", 7),
  trend_row("\\quad By publication year", "dated_publication", base_adj),
  trend_row("\\quad By year of measurement", "dated_measurement", base_adj),
  trend_row("\\quad Between reports, by mean year of measurement", "dated_between_within",
            paste0(base_adj, ", year within report")))
emit(s6_rows, "si_time_trend_specifications")
tr_models <- c("all_report_medians", "same_sample_year", "joint", "instrument_without", "instrument_with",
               "position_without", "position_with", "integration_without", "integration_with",
               "duration_without", "duration_with", "dated_publication", "dated_measurement", "dated_between_within")
src(co %>% filter(term == "decade", model %in% tr_models) %>%
      left_join(ms %>% select(model, observations, reports, first_year, last_year), by = "model") %>%
      select(model, observations, reports, first_year, last_year, slope_db_per_decade = estimate, ci_low, ci_high, p, sensitivity_q),
    "time_trend_specifications")
wd <- slope("dated_between_within", "within_decade")
WITHIN_PER_YEAR <- c(est = wd$estimate / 10, lo = wd$ci_low / 10, hi = wd$ci_high / 10)
MULTI_YEAR_REPORTS <- eo("27_measurement_year_support") %>% count(study_id) %>% filter(n > 1) %>% nrow()
SENS_Q_MIN <- min(co$sensitivity_q, na.rm = TRUE)

# ---- S7: reporting of measurement conditions -------------------------------------------
cov <- eo("27_covariate_coverage")
ins <- eo("27_instrument_coverage")
FIELD <- c(all = "All observations", method = "Continuous or spot sampling identified",
           occupancy = "Room occupied or unoccupied", income = "Country income group",
           instrument = "Instrument class identified", sampling_hours = "Duration of the observation, in hours",
           integration = "Integration time of the equivalent level", duration = "Total monitoring duration",
           position_reported = "Microphone position described", position = "Microphone position classified",
           measurement_year = "Year of measurement")
cw <- cov %>% pivot_wider(names_from = scope, values_from = c(observations, reports))
stopifnot(all(cw$field %in% names(FIELD)))
tu <- cw[cw$field == "all", ]
s7a <- row(FIELD[cw$field],
           sprintf("%s (%s)", big(cw$observations_table_units), pct(cw$observations_table_units, tu$observations_table_units)),
           sprintf("%s (%s)", big(cw$reports_table_units), pct(cw$reports_table_units, tu$reports_table_units)),
           big(cw$observations_joint_sample), big(cw$reports_joint_sample))
CLASS <- c(class_1 = "Class or type 1", class_2 = "Class or type 2", other_known = "Another stated specification",
           unreported = "Class not reported", unresolved = "Described, class not identifiable")
stopifnot(all(ins$instrument_class %in% names(CLASS)), sum(ins$observations) == tu$observations_table_units)
s7b <- row(paste0("\\quad ", CLASS[ins$instrument_class]),
           sprintf("%s (%s)", big(ins$observations), pct(ins$observations, tu$observations_table_units)),
           sprintf("%s (%s)", big(ins$reports), pct(ins$reports, tu$reports_table_units)), "", "")
emit(c(s7a, "\\addlinespace", head_row("Instrument class", 5), s7b), "si_measurement_conditions")
src(bind_rows(cov %>% mutate(field = FIELD[field]),
              ins %>% transmute(field = paste("Instrument:", CLASS[instrument_class]), observations, reports,
                                scope = "table_units")), "measurement_conditions")

# ---- S8: metrics by space group -----------------------------------------------------------
met <- eo("28_metric_summary")
METRIC <- c(laeq = "$L_{\\mathrm{Aeq}}$", lamax = "$L_{\\mathrm{Amax}}$", lapeak = "$L_{\\mathrm{Apeak}}$",
            lcpeak = "$L_{\\mathrm{Cpeak}}$", l1 = "$L_{1}$", l5 = "$L_{5}$", l10 = "$L_{10}$",
            l50 = "$L_{50}$", l90 = "$L_{90}$", l95 = "$L_{95}$", l99 = "$L_{99}$",
            LAmax_minus_LAeq = "$L_{\\mathrm{Amax}} - L_{\\mathrm{Aeq}}$",
            L10_minus_L90 = "$L_{10} - L_{90}$")
GROUPS <- c(All = "All spaces", SPACE_GROUP_LABELS)
stopifnot(all(met$metric %in% names(METRIC)), all(met$space_group %in% names(GROUPS)))
met <- met %>% mutate(metric = factor(metric, levels = names(METRIC)),
                      space_group = factor(space_group, levels = names(GROUPS))) %>%
  arrange(space_group, metric)
s8_rows <- unlist(lapply(split(met, met$space_group, drop = TRUE), function(d)
  c(head_row(GROUPS[as.character(d$space_group[1])], 5),
    row(paste0("\\quad ", METRIC[as.character(d$metric)]), big(d$observations), big(d$reports),
        num(d$median_db, 1),
        ifelse(d$observations > 1, sprintf("%s to %s", num(d$q1_db, 1), num(d$q3_db, 1)), "--")),
    "\\addlinespace")))
emit(head(s8_rows, -1), "si_metrics_by_space_group")
src(met %>% mutate(space_group = GROUPS[as.character(space_group)]), "metrics_by_space_group")

# ---- S9: frequency-band data ---------------------------------------------------------------
bl <- eo("28_band_levels")
band_type <- function(a, b) {
  s <- str_to_lower(paste(replace_na(a, ""), replace_na(b, "")))
  case_when(str_detect(s, "third|1/3") ~ "One-third octave", str_detect(s, "octave") ~ "Octave",
            TRUE ~ "As reported")
}
BAND_ORDER <- c("Octave", "One-third octave", "As reported")
s9 <- bl %>% mutate(band = band_type(band_metric, metric)) %>%
  group_by(study_id) %>%
  summarise(room_pairs = sum(table == "space"), source_pairs = sum(table == "source"),
            hz_low = min(hz), hz_high = max(hz),
            bands = paste(BAND_ORDER[BAND_ORDER %in% band], collapse = "; "),
            read_from = paste(c("Printed values", "Graph")[c(any(provenance %in% c("printed", "derived", "reported_narrative")),
                                                             any(provenance == "graph_estimated"))], collapse = "; "),
            .groups = "drop") %>%
  mutate(label = report_label(study_id)) %>% arrange(label_rank(label))
stopifnot(nrow(s9) == 59, sum(s9$room_pairs + s9$source_pairs) == 5013)
hz <- function(x) ifelse(x == round(x), big(x), formatC(x, format = "f", digits = 1))
emit(row(esc(s9$label), ifelse(s9$room_pairs > 0, big(s9$room_pairs), "--"),
         ifelse(s9$source_pairs > 0, big(s9$source_pairs), "--"),
         ifelse(s9$hz_low == s9$hz_high, hz(s9$hz_low), sprintf("%s to %s", hz(s9$hz_low), hz(s9$hz_high))),
         s9$bands, s9$read_from), "si_frequency_band_data")
src(s9 %>% select(label, room_pairs, source_pairs, hz_low, hz_high, bands, read_from), "frequency_band_data")
BAND_TOTALS <- c(reports = nrow(s9), pairs = nrow(bl), room = sum(s9$room_pairs), source = sum(s9$source_pairs),
                 room_reports = sum(s9$room_pairs > 0), source_reports = sum(s9$source_pairs > 0))

# ---- S10: staff personal exposure ------------------------------------------------------------
pd  <- eo("04_personal_dose_by_department")
act <- eo("19B_occupational_action_levels")
DEPT <- c(operating_room = "Operating rooms", obstetrics = "Obstetrics", pacu_recovery = "Post-anaesthesia care",
          other_department = "Other departments", ward_general = "General wards", critical_care = "Critical care")
stopifnot(all(pd$department_group %in% names(DEPT)))
pd <- pd %>% arrange(desc(n))
ACT <- c("personal LAeq >= 80 dB (EU lower action value)" = "Personal $L_{\\mathrm{Aeq}}$ of 80 dB(A) or more",
         "personal LAeq >= 85 dB (EU upper action value)" = "Personal $L_{\\mathrm{Aeq}}$ of 85 dB(A) or more",
         "LEX,8h >= 80 dB" = "$L_{\\mathrm{EX,8h}}$ of 80 dB(A) or more",
         "LEX,8h >= 85 dB" = "$L_{\\mathrm{EX,8h}}$ of 85 dB(A) or more")
stopifnot(all(act$metric %in% names(ACT)))
emit(c(head_row("Personal $L_{\\mathrm{Aeq}}$ by department", 5),
       row(paste0("\\quad ", DEPT[pd$department_group]), big(pd$n), big(pd$n_studies), num(pd$laeq_median, 1),
           ifelse(pd$n > 1, sprintf("%s to %s", num(pd$laeq_q1, 1), num(pd$laeq_q3, 1)), "--")),
       "\\addlinespace", head_row("Observations at or above occupational action values", 5),
       row(paste0("\\quad ", ACT[act$metric]),
           sprintf("%s of %s (%s\\%%)", big(act$n_exceed), big(act$n_total), pct(act$n_exceed, act$n_total)),
           big(act$n_studies), "", "")),
     "si_staff_personal_exposure")
src(bind_rows(pd %>% transmute(block = "by department", item = DEPT[department_group], observations = n,
                               reports = n_studies, median_db = laeq_median, q1_db = laeq_q1, q3_db = laeq_q3),
              act %>% transmute(block = "action values", item = metric, observations = n_total, reports = n_studies,
                                at_or_above = n_exceed)), "staff_personal_exposure")
PERSONAL_TOTAL <- c(obs = sum(pd$n))

# ---- S11: questionnaire evidence ---------------------------------------------------------------
pinv <- eo("28_perception_inventory")
qd   <- eo("28_questionnaire_domains")
qex  <- eo("28_questionnaire_examples")
PMETH <- c(questionnaire = "Questionnaire", questionnaire_with_other_source = "Questionnaire with another source",
           interview = "Interview", self_report = "Other self-report", other_recorded_source = "Other recorded source")
stopifnot(all(pinv$method %in% names(PMETH)))
pinv <- pinv %>% mutate(method = factor(method, levels = names(PMETH))) %>% arrange(method)
QDOM <- c(sleep = "Sleep", annoyance = "Noise annoyance", communication = "Communication",
          work_interference = "Interference with staff work")
qsum <- qd %>% group_by(questionnaire_domain) %>% summarise(records = n(), reports = n_distinct(study_id)) %>%
  arrange(desc(records))
stopifnot(all(qsum$questionnaire_domain %in% names(QDOM)))
pev <- read_csv(file.path(DATA_CLEAN, "perception_evidence.csv"), show_col_types = FALSE,
                col_types = cols(.default = col_character())) %>%
  filter(method %in% c("questionnaire", "questionnaire_with_other_source"))
QUESTIONNAIRE_ANY <- c(records = nrow(pev), reports = n_distinct(pev$study_id))
stopifnot(QUESTIONNAIRE_ANY[["records"]] == sum(pinv$records[pinv$method %in% c("questionnaire", "questionnaire_with_other_source")]))
emit(c(head_row("Source of listener evidence", 3),
       row(paste0("\\quad ", PMETH[as.character(pinv$method)]), big(pinv$records), big(pinv$reports)),
       row("\\quad Questionnaire, alone or with another source", big(QUESTIONNAIRE_ANY[["records"]]),
           big(QUESTIONNAIRE_ANY[["reports"]])),
       "\\addlinespace", head_row("Questionnaire outcomes by domain", 3),
       row(paste0("\\quad ", QDOM[qsum$questionnaire_domain]), big(qsum$records), big(qsum$reports))),
     "si_questionnaire_evidence")
src(bind_rows(pinv %>% transmute(block = "source", item = PMETH[as.character(method)], records, reports),
              qsum %>% transmute(block = "domain", item = QDOM[questionnaire_domain], records, reports)),
    "questionnaire_evidence")
QUESTIONNAIRE_TOTAL <- c(records = sum(pinv$records[pinv$method %in% c("questionnaire", "questionnaire_with_other_source")]))

ex_text <- read_csv(file.path(CODE_DIR, "si_questionnaire_examples_text.csv"), show_col_types = FALSE)
qex <- qex %>% left_join(ex_text, by = "obs_id")
stopifnot(!anyNA(qex$respondents), !anyNA(qex$measure_text))
EXDOM <- c(satisfaction = "Satisfaction", noisiness = "Noisiness", annoyance = "Noise annoyance",
           communication = "Communication", "sleep disturbance" = "Sleep", "work interference" = "Work interference")
stopifnot(all(qex$domain %in% names(EXDOM)))
val <- ifelse(is.na(qex$value), esc(qex$value_text),
              paste0(ifelse(qex$show_plus & qex$value > 0, "+", ""),
                     mapply(function(v, d) formatC(v, format = "f", digits = d), qex$value, qex$digits)))
stopifnot(!anyNA(val), all(val != ""))
emit(spaced(row(EXDOM[qex$domain], esc(report_label(qex$study_id)), esc(qex$respondents), esc(qex$measure_text), val)),
     "si_questionnaire_examples")
src(qex %>% transmute(domain = EXDOM[domain], report = report_label(study_id), respondents, measure = measure_text, value),
    "questionnaire_examples")

# ---- S12: qualitative records ---------------------------------------------------------------------
th  <- eo("28_extracted_themes")
tht <- read_csv(file.path(CODE_DIR, "si_qualitative_themes_text.csv"), show_col_types = FALSE)
thn <- th %>% count(study_id, name = "records") %>% left_join(tht, by = "study_id") %>%
  left_join(sm %>% select(study_id, country), by = "study_id") %>%
  mutate(label = report_label(study_id)) %>% arrange(label_rank(label))
stopifnot(nrow(thn) == 9, sum(thn$records) == 55, !anyNA(thn$themes))
emit(spaced(row(esc(thn$label), thn$country, esc(thn$method), esc(thn$respondents), thn$records, esc(thn$themes))),
     "si_qualitative_records")
src(thn %>% select(label, country, method, respondents, records, themes), "qualitative_records")

# ---- S13: noise-outcome associations ----------------------------------------------------------------
as_  <- eo("25_outcome_associations_report_level")
sens <- eo("25_association_sensitivity")
POP <- c(patient = "Patients", staff = "Staff")
OC  <- c(OUTCOME_LABELS)
assoc_block <- function(pop) {
  d <- as_ %>% filter(population == pop) %>% mutate(o = ifelse(stratum == "overall", 2, 1)) %>%
    arrange(desc(o), desc(r))
  row(paste0("\\quad ", OC[d$stratum]), big(d$reports), big(d$rows), est_ci(d$r, d$ci_low, d$ci_high, 3),
      pval(d$p), ifelse(is.na(d$q), "--", pval(d$q)))
}
SENS <- function(set) {
  out <- set
  out <- str_replace(out, "^all$", "All results")
  out <- str_replace(out, "^noise measured by instrument$", "Noise measured by instrument")
  out <- str_replace(out, "^design: cohort_longitudinal$", "Cohort and longitudinal designs")
  out <- str_replace(out, "^design: cross_sectional$", "Cross-sectional designs")
  out <- str_replace(out, "^design: other_observational$", "Other observational designs")
  out <- str_replace(out, "^without (.+) \\((\\d+) reports\\)$", "Without \\\\textit{\\1} (\\2 reports)")
  out <- str_replace(out, "^precision-effect test: r at zero standard error$",
                     "Precision-effect test")
  out <- str_replace_all(out, "&", "\\\\&")
  out
}
sens_block <- function(pop) {
  d <- sens %>% filter(population == pop, set != "all")
  stopifnot(!any(str_detect(SENS(d$set), "design:|_")))
  row(paste0("\\quad ", SENS(d$set)), big(d$reports), big(d$rows), est_ci(d$r, d$ci_low, d$ci_high, 3), pval(d$p), "--")
}
emit(c(head_row("Patients, overall and by outcome category", 6), assoc_block("patient"),
       "\\addlinespace", head_row("Patients, sensitivity analyses", 6), sens_block("patient"),
       "\\addlinespace", head_row("Staff, overall and by outcome category", 6), assoc_block("staff"),
       "\\addlinespace", head_row("Staff, sensitivity analyses", 6), sens_block("staff")),
     "si_outcome_associations")
src(bind_rows(as_ %>% transmute(population, set = stratum, reports, results = rows, r, ci_low, ci_high, p, q),
              sens %>% filter(set != "all") %>% transmute(population, set, reports, results = rows, r, ci_low, ci_high, p)),
    "outcome_associations")
acc_p <- eo("18_patient_row_accounting"); acc_s <- eo("19A_staff_row_accounting")
ASSOC_LEFT_OUT <- c(patient_direction = acc_p$rows[acc_p$src == "significant_direction_not_coded"],
                    patient_no_test = acc_p$rows[acc_p$src == "no_test_reported"],
                    staff_direction = acc_s$rows[acc_s$src == "significant_direction_not_coded"],
                    staff_no_test = acc_s$rows[acc_s$src == "no_test_reported"])

# ---- S14: change in sound level after intervention ------------------------------------------------------
est  <- eo("03_coarse_estimator_sensitivity")
flag <- eo("03_coarse_pool_sensitivity")
fam  <- eo("24A_intervention_family_fdr")
typ  <- eo("15A_intervention_type_ranking")
sub  <- eo("03_coarse_subgroup_by_type")
bias <- eo("16_intervention_pubbias")
conc <- eo("26_concentration_check")
bget <- function(m) bias$value[bias$metric == m]
all_k <- nrow(eo("15A_intervention_effects_full"))
dl <- conc %>% filter(set == "level change, all studies")
wo <- conc %>% filter(set == "level change, largest journal left out")
stopifnot(dl$k == all_k, abs(dl$estimate - as.numeric(est$pooled[est$estimator == "DL"])) < 0.01)
dl_p <- 2 * pnorm(-abs(dl$estimate / ((dl$ci_high - dl$ci_low) / (2 * qnorm(0.975)))))
ci_txt <- function(s) { p <- as.numeric(str_split_fixed(s, " to ", 2)); ci(p[1], p[2]) }
fam <- fam %>% left_join(sub %>% select(intervention_type, pi_low, pi_high), by = "intervention_type")
unspec <- typ %>% filter(type == "unspecified")
s14_rows <- c(
  head_row("All reports", 6),
  row("\\quad DerSimonian--Laird (primary)", big(dl$k), est_ci(dl$estimate, dl$ci_low, dl$ci_high),
      num(est$i2[est$estimator == "DL"], 1), pval(dl_p), "--"),
  row("\\quad Restricted maximum likelihood", big(all_k),
      sprintf("%s (%s)", num(est$pooled[est$estimator == "REML"]), ci_txt(est$ci[est$estimator == "REML"])),
      num(est$i2[est$estimator == "REML"], 1), "--", "--"),
  row("\\quad Paule--Mandel", big(all_k),
      sprintf("%s (%s)", num(est$pooled[est$estimator == "PM"]), ci_txt(est$ci[est$estimator == "PM"])),
      num(est$i2[est$estimator == "PM"], 1), "--", "--"),
  row(sprintf("\\quad Trim and fill, %d reports imputed", bget("imputed_studies")), big(all_k),
      num(bget("trimfill_adjusted")), "--", "--", "--"),
  row(sprintf("\\quad Without \\textit{%s}", esc(wo$largest_journal)), big(wo$k),
      est_ci(wo$estimate, wo$ci_low, wo$ci_high), "--", "--", "--"),
  row("\\quad With graph-read and derived levels", big(flag$k), est_ci(flag$pooled, flag$ci_low, flag$ci_high),
      num(flag$i2, 1), "--", "--"),
  "\\addlinespace", head_row("By intervention category", 6),
  row(paste0("\\quad ", ITYPE_LABELS[fam$intervention_type]), big(fam$k), est_ci(fam$pooled, fam$ci_low, fam$ci_high),
      num(fam$i2, 1), pval(fam$p), pval(fam$q)))
emit(s14_rows, "si_level_change_after_intervention")
src(bind_rows(
  tibble(set = c("DerSimonian-Laird", "REML", "Paule-Mandel"), reports = all_k, change_db = est$pooled, ci = est$ci, i2 = est$i2),
  tibble(set = "Trim and fill", reports = all_k + bget("imputed_studies"), change_db = bget("trimfill_adjusted")),
  tibble(set = "Without the journal contributing most reports", reports = wo$k, change_db = wo$estimate,
         ci = sprintf("%.2f to %.2f", wo$ci_low, wo$ci_high)),
  tibble(set = "With graph-read and derived levels", reports = flag$k, change_db = flag$pooled,
         ci = sprintf("%.2f to %.2f", flag$ci_low, flag$ci_high), i2 = flag$i2),
  fam %>% transmute(set = ITYPE_LABELS[intervention_type], reports = k, change_db = pooled,
                    ci = sprintf("%.2f to %.2f", ci_low, ci_high), i2, p, q)),
  "level_change_after_intervention")
EGGER <- c(z = bget("egger_z"), p = bget("egger_p"))
LEVEL_JOURNAL <- c(journal = wo$largest_journal)

# ---- S15: outcomes after intervention ---------------------------------------------------------------------
io  <- eo("26_intervention_outcomes_pooled")
rct <- eo("26_intervention_outcomes_randomised")
sse <- eo("26_small_study_effects")
io_row <- function(label, d, digits = 3)
  row(paste0("\\quad ", label), big(d$reports), big(d$rows), est_ci(d$r, d$ci_low, d$ci_high, digits), pval(d$p),
      if ("q" %in% names(d)) ifelse(is.na(d$q), "--", pval(d$q)) else "--",
      if ("reports_favourable" %in% names(d)) sprintf("%d / %d", d$reports_favourable, d$reports_unfavourable) else "--")
io_get <- function(pop, by_, stratum_ = NULL) {
  d <- io %>% filter(population == pop, by == by_)
  if (!is.null(stratum_)) d <- d %>% filter(stratum == stratum_)
  d %>% arrange(desc(r))
}
strat_lab <- function(x) dplyr::coalesce(OUTCOME_LABELS[x], ITYPE_LABELS[x], DESIGN_LABELS[x])
block <- function(pop, by_) { d <- io_get(pop, by_); stopifnot(!anyNA(strat_lab(d$stratum))); io_row(strat_lab(d$stratum), d) }
conc_o <- conc %>% filter(str_starts(set, "outcomes, largest journal left out")) %>%
  mutate(stratum = ifelse(str_detect(set, ": "), str_remove(set, "^.*: "), "overall"),
         o = ifelse(stratum == "overall", 2, 1)) %>% arrange(desc(o), desc(estimate))
conc_rows <- row(paste0("\\quad ", OUTCOME_LABELS[conc_o$stratum]), big(conc_o$k), "--",
                 est_ci(conc_o$estimate, conc_o$ci_low, conc_o$ci_high, 3), "--", "--", "--")
rct_d <- rct %>% filter(stratum != "overall") %>% arrange(desc(r))
SSE <- c("patients, all designs" = "All reports", "patients, randomised" = "Randomised trials",
         "patients, non-randomised" = "Non-randomised reports")
stopifnot(all(sse$set %in% names(SSE)))
sse_rows <- row(paste0("\\quad ", SSE[sse$set]), big(sse$reports), "--",
                est_ci(sse$r_at_zero_se, sse$ci_low, sse$ci_high, 3), pval(sse$slope_p), "--", "--")
s15_rows <- c(
  head_row("Patients", 7), io_row("All outcomes", io_get("patient", "overall")),
  "\\addlinespace", head_row("Patients, by outcome category", 7), block("patient", "outcome family"),
  "\\addlinespace", head_row("Patients, by intervention category", 7), block("patient", "intervention family"),
  "\\addlinespace", head_row("Patients, by design", 7), block("patient", "design"),
  "\\addlinespace", head_row("Patients, randomised trials by outcome category", 7),
  io_row(OUTCOME_LABELS[rct_d$stratum], rct_d),
  "\\addlinespace", head_row(sprintf("Patients, without \\textit{%s}", esc(unique(conc_o$largest_journal))), 7), conc_rows,
  "\\addlinespace", head_row("Patients, precision-effect test ($r$ at zero standard error; $p$ for the slope)", 7), sse_rows,
  "\\addlinespace", head_row("Staff", 7), io_row("All outcomes", io_get("staff", "overall")),
  block("staff", "outcome family"), block("staff", "intervention family"), block("staff", "design"))
emit(s15_rows, "si_outcomes_after_intervention")
src(bind_rows(io %>% transmute(block = paste(population, by), stratum, reports, results = rows, r, ci_low, ci_high, p, q,
                               reports_favourable, reports_unfavourable),
              rct %>% transmute(block = "patient randomised", stratum, reports, results = rows, r, ci_low, ci_high, p, q,
                                reports_favourable, reports_unfavourable),
              conc_o %>% transmute(block = "patient without the journal contributing most reports", stratum,
                                   reports = k, r = estimate, ci_low, ci_high),
              sse %>% transmute(block = "precision-effect test", stratum = SSE[set], reports, r = r_at_zero_se,
                                ci_low, ci_high, p = slope_p)), "outcomes_after_intervention")
acc_io <- eo("26_row_accounting")
io_left <- function(pop, st) {
  out <- acc_io$rows[acc_io$population_norm == pop & acc_io$status == st]
  stopifnot(length(out) == 1)
  out
}
IO_LEFT_OUT <- c(patient_direction = io_left("patient", "significant_direction_not_coded"),
                 patient_no_test = io_left("patient", "no_test_reported"),
                 staff_direction = io_left("staff", "significant_direction_not_coded"),
                 staff_no_test = io_left("staff", "no_test_reported"))
IO_JOURNAL <- c(journal = unique(conc_o$largest_journal), reports = unique(conc_o$reports_in_it),
                all = io_get("patient", "overall")$reports)

# ---- S16: randomised trials -----------------------------------------------------------------------------------
ioe <- eo("26_intervention_outcome_effects")
tr  <- ioe %>% filter(design == "randomised", population_norm == "patient", is.finite(r_equiv))
trt <- read_csv(file.path(CODE_DIR, "si_randomised_trials_text.csv"), show_col_types = FALSE)
stopifnot(n_distinct(tr$study_id) == 9, setequal(unique(tr$study_id), trt$study_id),
          nrow(tr) == rct$rows[rct$stratum == "overall"])
dirs <- tr %>% mutate(oc = factor(OUTCOME_LABELS[oc], levels = OUTCOME_LABELS[c("sleep", "psychological", "clinical", "physiological", "behavioural")])) %>%
  group_by(study_id, oc) %>%
  summarise(fav = sum(r_equiv > 0), unfav = sum(r_equiv < 0), nul = sum(r_equiv == 0), .groups = "drop") %>%
  group_by(study_id) %>%
  summarise(results = paste(sprintf("%s %d/%d/%d", oc, fav, unfav, nul), collapse = "; "), n = NA, .groups = "drop")
nmax <- tr %>% group_by(study_id) %>% summarise(participants = max(n))
s16 <- trt %>% left_join(dirs %>% select(-n), by = "study_id") %>% left_join(nmax, by = "study_id") %>%
  left_join(sm %>% select(study_id, country), by = "study_id") %>%
  mutate(label = report_label(study_id)) %>% arrange(order)
stopifnot(!anyNA(s16$results), all(s16$participants == s16$participants_check))
TRIAL_GROUPS <- c(patient = "Devices worn by patients", room = "Changes to the room or the team",
                  "care programme" = "Care programme")
stopifnot(all(s16$acts_on %in% names(TRIAL_GROUPS)))
s16_rows <- unlist(lapply(names(TRIAL_GROUPS), function(g) {
  d <- s16 %>% filter(acts_on == g)
  c(if (g != names(TRIAL_GROUPS)[1]) "\\addlinespace", head_row(TRIAL_GROUPS[g], 6),
    spaced(row(esc(d$label), esc(paste0(d$country, "; ", d$setting)), big(d$participants),
               esc(d$intervention), esc(d$room_level), d$results)))
}))
emit(s16_rows, "si_randomised_trials")
src(s16 %>% select(label, country, setting, participants, intervention, acts_on, room_level, results), "randomised_trials")
TRIAL_TARGETS <- table(s16$acts_on)

# ---- S17: source levels by category and metric --------------------------------------------------------------------
sl  <- eo("29_source_levels")
slm <- eo("29_source_levels_by_metric")
SRC_ORDER <- c("impact_event", "equipment", "human", "activity", "alarm", "hvac", "event_evidence", "other", "unknown")
SMET <- c("equivalent level" = "Equivalent level", "sound pressure level" = "Sound pressure level",
          "central level" = "Other central level")
stopifnot(setequal(sl$category, SRC_ORDER), all(slm$source_level_metric %in% names(SMET)), sum(sl$records) == 1307)
s17_rows <- unlist(lapply(SRC_ORDER, function(cat_) {
  a <- sl %>% filter(category == cat_)
  m <- slm %>% filter(category == cat_) %>% arrange(match(source_level_metric, names(SMET)))
  c(if (cat_ != SRC_ORDER[1]) "\\addlinespace", row(SOURCE_LABELS[cat_], "All metrics", big(a$records), big(a$reports), num(a$median_db, 1),
        sprintf("%s (%s)", big(a$above_70), pct(a$above_70, a$records))),
    row("", SMET[m$source_level_metric], big(m$records), big(m$reports), num(m$median_db, 1),
        sprintf("%s (%s)", big(m$above_70), pct(m$above_70, m$records))))
}))
emit(s17_rows, "si_source_levels")
src(bind_rows(sl %>% mutate(source_level_metric = "all metrics"), slm) %>%
      mutate(category = SOURCE_LABELS[category]) %>%
      select(category, metric = source_level_metric, records, reports, median_db, above_70), "source_levels")

# ---- S18: source entries by decade ---------------------------------------------------------------------------------
sd_ <- eo("29_sources_by_decade")
stopifnot(setequal(unique(sd_$category), SRC_ORDER))
tot_d <- sd_ %>% distinct(decade, all_rows, source_reports)
stopifnot(sum(tot_d$all_rows) == 2786)
wide <- sd_ %>% mutate(cell = sprintf("%s (%d)", big(records), reports)) %>%
  select(decade, category, cell) %>% pivot_wider(names_from = category, values_from = cell) %>%
  left_join(tot_d, by = "decade") %>% arrange(decade)
emit(row(paste0(wide$decade, "s"), sprintf("%s (%d)", big(wide$all_rows), wide$source_reports),
         wide$equipment, wide$alarm, wide$activity, wide$human, wide$impact_event, wide$event_evidence,
         wide$other, wide$hvac, wide$unknown), "si_sources_by_decade")
src(sd_ %>% transmute(decade = paste0(decade, "s"), category = SOURCE_LABELS[category], entries = records, reports,
                      all_entries = all_rows, all_reports = source_reports), "sources_by_decade")
SOURCE_REPORTS <- n_distinct(read_csv(file.path(DATA_CLEAN, "source_profile.csv"), show_col_types = FALSE,
                                      guess_max = 5000)$study_id)

# ---- numbers quoted in captions and Supplementary Methods ------------------------------------------------------------
facts <- c(
  sprintf("\\newcommand{\\LowerMiddleReports}{%d}", INCOME_SPLIT[["lower_middle"]]),
  sprintf("\\newcommand{\\LowIncomeReports}{%d}", INCOME_SPLIT[["low"]]),
  sprintf("\\newcommand{\\JointObs}{%s}", big(jn$observations)),
  sprintf("\\newcommand{\\JointReports}{%s}", big(jn$reports)),
  sprintf("\\newcommand{\\VarianceReduction}{%.0f}", 100 * VAR_REDUCTION),
  sprintf("\\newcommand{\\NightAboveForty}{%d}", NIGHT_REF[["above40"]]),
  sprintf("\\newcommand{\\NightAboveFortyFive}{%d}", NIGHT_REF[["above45"]]),
  sprintf("\\newcommand{\\NightObs}{%d}", NIGHT_REF[["n"]]),
  sprintf("\\newcommand{\\PairLocations}{%d}", nrow(pair)),
  sprintf("\\newcommand{\\PairReports}{%d}", n_distinct(pair$study_id)),
  sprintf("\\newcommand{\\PairDayMinusNight}{%s}", num(PAIR_DAY_MINUS_NIGHT)),
  sprintf("\\newcommand{\\WithinPerYear}{%s (95\\%% CI %s)}", num(WITHIN_PER_YEAR[["est"]]),
          ci(WITHIN_PER_YEAR[["lo"]], WITHIN_PER_YEAR[["hi"]])),
  sprintf("\\newcommand{\\MultiYearReports}{%d}", MULTI_YEAR_REPORTS),
  sprintf("\\newcommand{\\SensitivityQMin}{%s}", num(floor(SENS_Q_MIN * 100) / 100)),
  sprintf("\\newcommand{\\TableUnitObs}{%s}", big(tu$observations_table_units)),
  sprintf("\\newcommand{\\TableUnitReports}{%s}", big(tu$reports_table_units)),
  sprintf("\\newcommand{\\BandReports}{%d}", BAND_TOTALS[["reports"]]),
  sprintf("\\newcommand{\\BandPairs}{%s}", big(BAND_TOTALS[["pairs"]])),
  sprintf("\\newcommand{\\BandRoomPairs}{%s}", big(BAND_TOTALS[["room"]])),
  sprintf("\\newcommand{\\BandRoomReports}{%d}", BAND_TOTALS[["room_reports"]]),
  sprintf("\\newcommand{\\BandSourcePairs}{%s}", big(BAND_TOTALS[["source"]])),
  sprintf("\\newcommand{\\BandSourceReports}{%d}", BAND_TOTALS[["source_reports"]]),
  sprintf("\\newcommand{\\PersonalObs}{%s}", big(PERSONAL_TOTAL[["obs"]])),
  sprintf("\\newcommand{\\QuestionnaireRecords}{%s}", big(QUESTIONNAIRE_TOTAL[["records"]])),
  sprintf("\\newcommand{\\QuestionnaireReports}{%s}", big(QUESTIONNAIRE_ANY[["reports"]])),
  sprintf("\\newcommand{\\QualRecords}{%d}", sum(thn$records)),
  sprintf("\\newcommand{\\AssocLeftOutPatientDirection}{%d}", ASSOC_LEFT_OUT[["patient_direction"]]),
  sprintf("\\newcommand{\\AssocLeftOutPatientNoTest}{%d}", ASSOC_LEFT_OUT[["patient_no_test"]]),
  sprintf("\\newcommand{\\AssocLeftOutStaffDirection}{%d}", ASSOC_LEFT_OUT[["staff_direction"]]),
  sprintf("\\newcommand{\\AssocLeftOutStaffNoTest}{%d}", ASSOC_LEFT_OUT[["staff_no_test"]]),
  sprintf("\\newcommand{\\LevelReports}{%d}", all_k),
  sprintf("\\newcommand{\\EggerZ}{%s}", num(EGGER[["z"]])),
  sprintf("\\newcommand{\\EggerP}{%s}", num(EGGER[["p"]])),
  sprintf("\\newcommand{\\TopJournal}{%s}", esc(IO_JOURNAL[["journal"]])),
  sprintf("\\newcommand{\\TopJournalReports}{%s}", IO_JOURNAL[["reports"]]),
  sprintf("\\newcommand{\\OutcomeReports}{%s}", IO_JOURNAL[["all"]]),
  sprintf("\\newcommand{\\IoLeftOutPatientDirection}{%d}", IO_LEFT_OUT[["patient_direction"]]),
  sprintf("\\newcommand{\\IoLeftOutPatientNoTest}{%d}", IO_LEFT_OUT[["patient_no_test"]]),
  sprintf("\\newcommand{\\IoLeftOutStaffDirection}{%d}", IO_LEFT_OUT[["staff_direction"]]),
  sprintf("\\newcommand{\\IoLeftOutStaffNoTest}{%d}", IO_LEFT_OUT[["staff_no_test"]]),
  sprintf("\\newcommand{\\SourceLevelObs}{%s}", big(sum(sl$records))),
  sprintf("\\newcommand{\\SourceEntries}{%s}", big(sum(tot_d$all_rows))),
  sprintf("\\newcommand{\\SourceReports}{%d}", SOURCE_REPORTS))
stopifnot(LEVEL_JOURNAL[["journal"]] == IO_JOURNAL[["journal"]])
emit(facts, "si_quoted_numbers")
message("done: Supplementary Tables S2-S18")
