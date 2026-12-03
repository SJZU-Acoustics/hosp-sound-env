# =============================================================================
# Table 1 -- Sound levels by functional unit.
# Columns: unit; reports and verified LAeq observations in the hierarchical
# model; hierarchical estimate (95% CI); reports in the two-stage pool (k);
# two-stage pooled LAeq (95% CI); 95% prediction interval.
# Rows are ordered by the hierarchical estimate, highest first. Counts use the
# selection of the hierarchical model: verified LAeq of 20-130 dB(A) in units
# with at least three reports.
# =============================================================================
source("code/plot_style.R")

sn <- read_csv(file.path(DATA_CLEAN, "space_noise.csv"), show_col_types = FALSE,
               guess_max = 50000)
nc <- function(x) { x <- str_to_lower(str_trim(as.character(x)))
                    ifelse(is.na(x) | x == "", "unknown", x) }
hier <- eo("21_hierarchical_vs_dl")

strict <- sn %>%
  mutate(laeq = suppressWarnings(as.numeric(laeq_db_mid)), unit = nc(unit_type_norm)) %>%
  filter(laeq_db_flag == "exact", is.finite(laeq), laeq >= 20, laeq <= 130)
units_ok <- strict %>% group_by(unit) %>%
  summarise(reports = n_distinct(study_id), .groups = "drop") %>%
  filter(reports >= 3, unit != "unknown") %>% pull(unit)
model_rows <- strict %>% filter(unit %in% units_ok)
stopifnot(setequal(units_ok, hier$unit), nrow(model_rows) == 3366,
          n_distinct(model_rows$study_id) == 207)
counts <- model_rows %>% group_by(unit) %>%
  summarise(reports = n_distinct(study_id), observations = n(), .groups = "drop")

dl <- eo("02_space_pooled_by_unit") %>%
  select(unit, k, pooled, pooled_low = ci_low, pooled_high = ci_high, pi_low, pi_high)
stopifnot(all(dl$unit %in% hier$unit))

tab1 <- hier %>%
  select(unit, hier_est, hier_ci_low, hier_ci_high) %>%
  left_join(counts, by = "unit") %>%
  left_join(dl, by = "unit") %>%
  arrange(desc(hier_est)) %>%
  mutate(unit_lab = UNIT_LABELS[unit])
stopifnot(!anyNA(tab1$unit_lab), !anyNA(tab1$reports))

f1 <- function(x) gsub("-", "$-$", sprintf("%.1f", x), fixed = TRUE)
ci <- function(est, lo, hi) ifelse(is.na(est), "--", sprintf("%s (%s to %s)", f1(est), f1(lo), f1(hi)))
rng <- function(lo, hi) ifelse(is.na(lo), "--", sprintf("%s to %s", f1(lo), f1(hi)))
rows <- tab1 %>%
  transmute(row = sprintf("%s & %d & %s & %s & %s & %s & %s \\\\",
                          unit_lab, reports, format(observations, big.mark = ",", trim = TRUE),
                          ci(hier_est, hier_ci_low, hier_ci_high),
                          ifelse(is.na(k), "--", as.character(k)),
                          ci(pooled, pooled_low, pooled_high), rng(pi_low, pi_high))) %>%
  pull(row)
writeLines(rows, file.path(OUT_DIR, "tab1_rows.tex"))

out <- tab1 %>%
  transmute(unit = unit_lab, reports, observations,
            hierarchical_laeq_dba = hier_est, hierarchical_ci_low = hier_ci_low,
            hierarchical_ci_high = hier_ci_high, pooled_reports_k = k,
            pooled_laeq_dba = round(pooled, 2), pooled_ci_low = round(pooled_low, 2),
            pooled_ci_high = round(pooled_high, 2), prediction_low = round(pi_low, 2),
            prediction_high = round(pi_high, 2))
write_csv(out, file.path(OUT_DIR, "tab1_unit_league.csv"), na = "")
write_csv(out, file.path(SRC_DIR, "table1.csv"), na = "")
message("Table 1 written: ", nrow(tab1), " units; ", sum(tab1$observations),
        " observations; ", n_distinct(model_rows$study_id), " reports")
