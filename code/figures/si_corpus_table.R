# =============================================================================
# Supplementary Table S1 -- the 686 included reports.
# Writes the longtable body rows to output/tables/si_included_reports.tex from
# the study_master sheet, in the alphabetical order of the report labels.
# =============================================================================
source("code/si_helpers.R")

tab <- REPORTS %>% arrange(as.integer(list_order)) %>%
  mutate(country_or_area = coalesce(area_within_china, country),
         country_or_area = if_else(country_or_area == "unknown", "Not stated", country_or_area),
         country_or_area = str_replace_all(country_or_area, fixed("; "), " and ")) %>%
  select(label, title, journal, country_or_area, year, doi)
write_csv(tab, file.path(SRC_DIR, "si_included_reports.csv"), na = "")
stopifnot(nrow(tab) == 686, !anyNA(tab$label), !anyNA(tab$title), !anyNA(tab$journal))

# DOIs go through \url{}, which needs no escaping for the characters present
stopifnot(!any(grepl("[%#{}<>~^ ]", tab$doi[!is.na(tab$doi)])))

rows <- sprintf("%s & %s & %s & %s & %s \\\\ \\addlinespace[2pt]",
                esc(tab$label), esc(tab$title), esc(tab$journal), esc(tab$country_or_area),
                ifelse(is.na(tab$doi) | tab$doi == "", "--", sprintf("\\url{%s}", tab$doi)))
emit(rows, "si_included_reports")
message(sprintf("  %d reports; %d without a DOI; %d countries or areas named",
                nrow(tab), sum(is.na(tab$doi)), n_distinct(tab$country_or_area)))
