# =============================================================================
# 01  Inventory of the data: numbers of reports and records, reports by
#     country and publication year, outcome records by population.
# =============================================================================
source("code/helpers.R")

sm  <- read_csv(file.path(DATA_CLEAN, "study_master.csv"),   show_col_types = FALSE)
sn  <- read_csv(file.path(DATA_CLEAN, "space_noise.csv"),    show_col_types = FALSE)
src <- read_csv(file.path(DATA_CLEAN, "source_profile.csv"), show_col_types = FALSE)
eff <- read_csv(file.path(DATA_CLEAN, "effect_outcomes.csv"),show_col_types = FALSE)
pd  <- read_csv(file.path(DATA_CLEAN, "personal_dose.csv"),  show_col_types = FALSE)

# ---- overall inventory ----------------------------------------------------------
inv <- tibble(
  metric = c("reports", "unique DOI", "countries (distinct entries)", "year min", "year max",
             "space_noise rows", "source_profile rows",
             "effect_outcomes rows", "personal_dose rows"),
  value = c(nrow(sm), n_distinct(sm$doi), n_distinct(sm$country),
            min(sm$year_num, na.rm = TRUE), max(sm$year_num, na.rm = TRUE),
            nrow(sn), nrow(src), nrow(eff), nrow(pd))
)
write_out(inv, "01_inventory_overall")

# ---- reports contributing to each table ---------------------------------------------
cov <- tibble(
  table = c("space_noise", "source_profile", "effect_outcomes", "personal_dose"),
  n_rows = c(nrow(sn), nrow(src), nrow(eff), nrow(pd)),
  n_reports = c(n_distinct(sn$study_id), n_distinct(src$study_id),
                n_distinct(eff$study_id), n_distinct(pd$study_id))
)
write_out(cov, "01_table_coverage")

# ---- outcome records by population ----------------------------------------------------
pop_tab <- eff %>% mutate(population = str_to_lower(coalesce(population_norm, "unknown"))) %>%
  count(population, sort = TRUE) %>% mutate(share = n / sum(n))
write_out(pop_tab, "01_effect_population_counts")

# ---- reports by country ------------------------------------------------------------------
country_tab <- sm %>% mutate(country = str_trim(coalesce(country, "unknown"))) %>%
  count(country, sort = TRUE) %>% mutate(share = n / sum(n))
write_out(country_tab, "01_country_counts")

# ---- reports by publication year ----------------------------------------------------------
year_tab <- sm %>% filter(!is.na(year_num)) %>% count(year_num)
write_out(year_tab, "01_year_counts")
