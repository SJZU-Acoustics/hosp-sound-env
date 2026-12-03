# =============================================================================
# 27  Mixed models of verified LAeq observations on publication year,
#     functional unit, monitoring method, room occupancy and country income
#     group, with a random intercept for each report (restricted maximum
#     likelihood, Satterthwaite degrees of freedom).
#     - how often each measurement condition is reported;
#     - the model with publication year alone and the jointly adjusted model,
#       fitted to the same observations;
#     - instrument class, microphone position, integration time and monitoring
#       duration, each added in the subset of observations that state it;
#     - the year of measurement in place of the publication year;
#     - the regression of report medians on publication year.
# =============================================================================
source("code/helpers.R")
source("code/measurement_context.R")
source("code/income_groups.R")
s <- read_csv(file.path(DATA_CLEAN, "space_noise.csv"), show_col_types = FALSE)
suppressMessages(library(lmerTest))
master <- read_csv(file.path(DATA_CLEAN, "study_master.csv"), show_col_types = FALSE)
s <- read_context(s) %>% filter(strict_laeq, laeq_db_flag == "exact", between(laeq_db_mid, 20, 130)) %>%
  left_join(select(master, study_id, country, year_num), by = "study_id") %>%
  mutate(level = laeq_db_mid, decade = (year_num - 2000) / 10,
         income = if_else(is.na(country) | country == "unknown", NA_character_, map_income(country)),
         unit = unit_type_norm, method = na_if(sampling_method, "unresolved"),
         occupancy = na_if(room_occupancy, "unresolved"),
         instrument = na_if(na_if(instrument_class, "unreported"), "unresolved"),
         position = na_if(microphone_position, "unresolved"),
         integration = log2(integration_seconds), duration = log2(monitoring_hours))
units <- read_csv(file.path(OUT_DIR, "21_hierarchical_vs_dl.csv"), show_col_types = FALSE)$unit
scope <- filter(s, unit %in% units)
joint <- scope %>% drop_na(decade, unit, method, occupancy, income) %>%
  mutate(unit = relevel(factor(unit), "patient_room"))
coverage <- function(d, scope_label) {
  tibble(field = c("all", "method", "occupancy", "income", "instrument", "sampling_hours",
                   "integration", "duration", "position_reported", "position", "measurement_year")) %>%
    rowwise() %>% mutate(available = list(if (field == "all") seq_len(nrow(d)) else
      if (field == "position_reported") which(d$position_reported) else which(!is.na(d[[field]]))),
      observations = length(available), reports = n_distinct(d$study_id[available]), scope = scope_label) %>%
    ungroup() %>% select(-available)
}
write_out(bind_rows(coverage(scope, "table_units"), coverage(joint, "joint_sample")), "27_covariate_coverage")
write_out(scope %>% group_by(instrument_class) %>% summarise(observations = n(), reports = n_distinct(study_id),
  .groups = "drop"), "27_instrument_coverage")

support <- map_dfr(c("unit", "income", "method", "occupancy"), function(field) {
  joint %>% group_by(value = .data[[field]]) %>%
    summarise(observations = n(), reports = n_distinct(study_id), .groups = "drop") %>%
    mutate(factor = field, value = as.character(value))
})
write_out(support, "27_joint_factor_support")
# Unit contrasts with patient rooms without adjustment, on the observations of the joint model.
m_unit <- lmer(level ~ unit + (1|study_id), data = joint, REML = TRUE, control = lmerControl(optimizer = "bobyqa"))
cu <- as.data.frame(coef(summary(m_unit)))
write_out(tibble(term = rownames(cu), estimate = cu$Estimate, se = cu$`Std. Error`,
                 ci_low = cu$Estimate - qt(0.975, cu$df) * cu$`Std. Error`,
                 ci_high = cu$Estimate + qt(0.975, cu$df) * cu$`Std. Error`), "27_unit_contrasts_same_sample")
base_terms <- c("decade", "unit", "method", "occupancy", "income")
fits <- list()
account <- list()
fit_model <- function(d, terms, label) {
  d <- droplevels(as.data.frame(d))
  absent <- terms[vapply(d[terms], function(x) n_distinct(x) < 2, logical(1))]
  terms <- setdiff(terms, absent)
  info <- tibble(model = label, observations = nrow(d), reports = n_distinct(d$study_id),
    first_year = if (nrow(d)) 2000 + min(d$decade) * 10 else NA_real_,
    last_year = if (nrow(d)) 2000 + max(d$decade) * 10 else NA_real_,
    constant_terms = paste(absent, collapse = ", "))
  if (!"decade" %in% terms || info$reports < 3 || nrow(d) <= info$reports) {
    account[[label]] <<- mutate(info, status = "insufficient independent reports or time coverage")
    return(invisible(NULL))
  }
  m <- lmer(reformulate(c(terms, "(1|study_id)"), "level"), data = d, REML = TRUE,
            control = lmerControl(optimizer = "bobyqa"))
  co <- as.data.frame(coef(summary(m)))
  fits[[label]] <<- tibble(model = label, term = rownames(co), estimate = co$Estimate,
    se = co[["Std. Error"]], df = co$df, ci_low = estimate - qt(.975, df) * se,
    ci_high = estimate + qt(.975, df) * se, p = co[["Pr(>|t|)"]])
  absent_co <- names(which(is.na(fixef(m, add.dropped = TRUE))))
  account[[label]] <<- mutate(info, status = "estimated", aliased_terms = paste(absent_co, collapse = ", "),
    between_report_sd = as.numeric(attr(VarCorr(m)$study_id, "stddev")), residual_sd = sigma(m),
    singular = isSingular(m))
}
fit_model(joint, "decade", "same_sample_year")
fit_model(joint, base_terms, "joint")
for (variable in c("instrument", "position", "integration", "duration")) {
  d <- joint %>% filter(!is.na(.data[[variable]]))
  fit_model(d, base_terms, paste0(variable, "_without"))
  fit_model(d, c(base_terms, variable), paste0(variable, "_with"))
}
dated <- joint %>% filter(is.finite(measurement_year))
fit_model(dated, base_terms, "dated_publication")
fit_model(mutate(dated, decade = (measurement_year - 2000) / 10), base_terms, "dated_measurement")
# Separate differences between reports from differences between measurement years within a report.
dated <- dated %>% group_by(study_id) %>%
  mutate(report_year = mean(unique(measurement_year)), within_decade = (measurement_year - report_year) / 10) %>%
  ungroup()
write_out(dated %>% count(study_id, measurement_year, name = "observations"), "27_measurement_year_support")
fit_model(mutate(dated, decade = (report_year - 2000) / 10), c(base_terms, "within_decade"),
          "dated_between_within")
# Regression of report medians on publication year, all verified LAeq observations.
med <- s %>% group_by(study_id, decade) %>% summarise(level = median(level), .groups = "drop")
m <- lm(level ~ decade, data = med)
ci <- confint(m)["decade", ]
fits[["all_report_medians"]] <- tibble(model = "all_report_medians", term = "decade",
  estimate = coef(m)[["decade"]], se = summary(m)$coef["decade", 2], df = df.residual(m),
  ci_low = ci[1], ci_high = ci[2], p = summary(m)$coef["decade", 4])
account[["all_report_medians"]] <- tibble(model = "all_report_medians", observations = nrow(s),
  reports = nrow(med), first_year = min(s$year_num), last_year = max(s$year_num), status = "estimated")
write_out(bind_rows(account), "27_model_samples")
coefficients <- bind_rows(fits)
checks <- coefficients %>% filter(term == "decade", model %in% paste0(c("instrument", "position", "integration", "duration"), "_with")) %>%
  transmute(model, term, sensitivity_q = p.adjust(p, method = "BH"))
write_out(left_join(coefficients, checks, by = c("model", "term")), "27_model_coefficients")
