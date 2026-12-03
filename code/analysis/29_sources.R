# =============================================================================
# 29  Sound sources: entries by publication decade and category, and the
#     printed broadband levels of sources by category and metric.
# =============================================================================
source("code/helpers.R")
src <- read_csv(file.path(DATA_CLEAN, "source_profile.csv"), show_col_types = FALSE)
master <- read_csv(file.path(DATA_CLEAN, "study_master.csv"), show_col_types = FALSE)
src <- src %>% left_join(select(master, study_id, year_num), by = "study_id") %>%
  mutate(decade = floor(year_num / 10) * 10, category = coalesce(source_category_norm, "unknown"))
totals <- src %>% group_by(decade) %>% summarise(all_rows = n(), source_reports = n_distinct(study_id),
  .groups = "drop")
counts <- src %>% group_by(decade, category) %>% summarise(records = n(), reports = n_distinct(study_id),
  .groups = "drop") %>% complete(decade, category, fill = list(records = 0L, reports = 0L)) %>%
  left_join(totals, by = "decade") %>%
  mutate(percent_of_rows = 100 * records / all_rows, percent_of_reports = 100 * reports / source_reports)
write_out(counts, "29_sources_by_decade")
s <- src %>% filter(source_level_flag == "exact", between(laeq_db_mid, 20, 140))
profile <- function(d) {
  d %>% summarise(records = n(), reports = n_distinct(study_id), median_db = median(laeq_db_mid),
    above_70 = sum(laeq_db_mid > 70), percent_above_70 = 100 * above_70 / records, .groups = "drop")
}
write_out(profile(group_by(s, category, source_level_metric)), "29_source_levels_by_metric")
write_out(profile(group_by(s, category)), "29_source_levels")
