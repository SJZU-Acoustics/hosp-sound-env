# =============================================================================
# Fig 5 -- Printed broadband levels of individual sound sources, by source
# category. Every observation is a point, coloured by the metric the report
# printed; box plots summarise categories with at least ten observations
# (centre line: median; box: quartiles; whiskers: most extreme value within
# 1.5 interquartile ranges of the box).
# =============================================================================
source("code/plot_style.R")

src <- read_csv(file.path(DATA_CLEAN, "source_profile.csv"), show_col_types = FALSE,
                guess_max = 5000) %>%
  mutate(category = coalesce(source_category_norm, "unknown")) %>%
  filter(source_level_flag == "exact", between(laeq_db_mid, 20, 140)) %>%
  rename(level = laeq_db_mid)

# the plotted observations must reproduce the tabulated counts and medians
tab <- eo("29_source_levels")
chk <- src %>% group_by(category) %>%
  summarise(records = n(), reports = n_distinct(study_id), median_db = median(level),
            above_70 = sum(level > 70), .groups = "drop") %>%
  inner_join(tab, by = "category", suffix = c("", "_tab"))
stopifnot(nrow(src) == 1307, nrow(chk) == nrow(tab), all(chk$records == chk$records_tab),
          all(chk$reports == chk$reports_tab), all(chk$above_70 == chk$above_70_tab),
          isTRUE(all.equal(chk$median_db, chk$median_db_tab)))

METRIC_LABELS <- c("equivalent level" = "Equivalent level",
                   "sound pressure level" = "Sound pressure level",
                   "central level" = "Other central level")
METRIC_COL <- c("Equivalent level" = "#0072B2", "Sound pressure level" = "#E69F00",
                "Other central level" = "#009E73")
ord <- chk %>% arrange(median_db) %>% mutate(row = row_number())
set.seed(13)
src <- src %>% left_join(ord %>% select(category, row, records), by = "category") %>%
  mutate(metric = factor(METRIC_LABELS[source_level_metric], levels = METRIC_LABELS),
         y = row + runif(n(), -0.3, 0.3))
stopifnot(!anyNA(src$metric), !anyNA(src$row))
XL <- c(20, 130)
stopifnot(min(src$level) >= XL[1], max(src$level) <= XL[2])

fig5 <- ggplot(src, aes(x = level)) +
  geom_point(aes(y = y, colour = metric, size = records < 10, alpha = records < 10),
             stroke = 0) +
  geom_boxplot(data = filter(src, records >= 10), aes(y = row, group = row),
               orientation = "y", width = 0.62, outlier.shape = NA, linewidth = 0.35,
               fill = NA, colour = "black") +
  scale_colour_manual(values = METRIC_COL) +
  scale_size_manual(values = c(`TRUE` = 1.3, `FALSE` = 0.7), guide = "none") +
  scale_alpha_manual(values = c(`TRUE` = 0.9, `FALSE` = 0.45), guide = "none") +
  scale_x_continuous(limits = XL, breaks = seq(20, 120, 20), expand = c(0, 0)) +
  scale_y_continuous(breaks = ord$row, labels = str_wrap(SOURCE_LABELS[ord$category], 18),
                     expand = expansion(add = 0.6)) +
  guides(colour = guide_legend(override.aes = list(size = 1.8, alpha = 1))) +
  labs(x = "Source level (dB)", y = NULL) +
  theme_pub(base_size = 8, axis_title_size = 9) +
  theme(legend.position = "top", legend.justification = "left",
        legend.title = element_blank(), legend.margin = margin(b = -3),
        axis.text.y = element_text(lineheight = 0.85),
        plot.margin = margin(4, 8, 4, 4))

save_fig(fig5, "fig5_sources.png", "double_column", height_in = 3.6)

write_csv(src %>% arrange(desc(row), study_id) %>%
            transmute(report_id = study_id, source_category = SOURCE_LABELS[category],
                      source = source_name, metric = as.character(metric), level_db = level),
          file.path(SRC_DIR, "fig5.csv"))
write_csv(ord %>% arrange(desc(row)) %>%
            transmute(source_category = SOURCE_LABELS[category], observations = records,
                      reports, median_db, above_70_db = above_70,
                      percent_above_70_db = round(100 * above_70 / records, 1)),
          file.path(SRC_DIR, "fig5_summary.csv"))
