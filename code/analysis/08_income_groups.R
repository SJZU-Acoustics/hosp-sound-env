# =============================================================================
# 08  Reports by World Bank income group of the country of measurement.
#     A report with no stated country has no income group; a report from two
#     countries takes the group of the first (both countries of every such
#     report fall in the same group).
# =============================================================================
source("code/helpers.R")
source("code/income_groups.R")

sm <- read_csv(file.path(DATA_CLEAN, "study_master.csv"), show_col_types = FALSE)
ctry <- function(x) str_trim(replace_na(as.character(x), "unknown"))

sm <- sm %>% mutate(country = ctry(country),
                    income = if_else(country == "unknown", NA_character_,
                                     map_income(str_trim(str_split_fixed(country, ";", 2)[, 1]))))

inc_ct <- sm %>% count(income) %>% mutate(share = pct(n/sum(n), 2)) %>% arrange(desc(n)) %>%
  mutate(income = replace_na(income, "Country not stated"))
write_out(inc_ct, "08_income_counts")
