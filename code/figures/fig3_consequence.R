# =============================================================================
# Fig 3 -- Associations between noise and outcomes, for patients and for staff.
# Pooled correlation equivalents with reports as the unit (results nested in
# reports, cluster-robust 95% CI), overall and by outcome category. Small
# points: one value per report in that row (hyperbolic tangent of the report's
# mean Fisher z). Positive r: more noise, worse outcome.
# Filled symbol: overall estimates with p < 0.05; category estimates with
# Benjamini-Hochberg q < 0.05 across the categories of one population.
# =============================================================================
source("code/plot_style.R")

minus_lab <- function(x) gsub("-", "−", formatC(x, format = "f", digits = 1), fixed = TRUE)

pooled <- eo("25_outcome_associations_report_level") %>%
  mutate(supported = ifelse(stratum == "overall", p < 0.05, q < 0.05))

rows_of <- function(file, population) {
  eo(file) %>%
    mutate(z = atanh(r_equiv), vz = 1 / (n - 3)) %>%
    filter(is.finite(z), is.finite(vz), vz > 0) %>%
    mutate(population = population)
}
rows <- bind_rows(rows_of("18_patient_effects_r", "patient"),
                  rows_of("19A_staff_effects_r", "staff"))
per_report <- bind_rows(
  rows %>% mutate(stratum = "overall"),
  rows %>% rename(stratum = oc)) %>%
  group_by(population, stratum, study_id) %>%
  summarise(r = tanh(mean(z)), results = n(), .groups = "drop") %>%
  semi_join(pooled, by = c("population", "stratum"))

# the report-level values must cover exactly the reports and results that were pooled
chk <- per_report %>% group_by(population, stratum) %>%
  summarise(reports = n(), rows = sum(results), .groups = "drop") %>%
  left_join(pooled %>% select(population, stratum, reports_p = reports, rows_p = rows),
            by = c("population", "stratum"))
stopifnot(nrow(chk) == nrow(pooled), all(chk$reports == chk$reports_p),
          all(chk$rows == chk$rows_p))

ROWS <- c("overall", "sleep", "psychological", "physiological", "clinical", "occupational",
          "behavioural")
stopifnot(all(pooled$stratum %in% ROWS))
OFFSET <- c(patient = 0.19, staff = -0.19)
# rows with one population only are centred on their tick
both <- pooled %>% count(stratum) %>% filter(n == 2) %>% pull(stratum)
ypos <- function(stratum, population)
  (length(ROWS) + 1 - match(stratum, ROWS)) + ifelse(stratum %in% both, OFFSET[population], 0)
POP_COL <- c(patient = COL_PATIENT, staff = COL_STAFF)

set.seed(13)
pooled <- pooled %>% mutate(y = ypos(stratum, population))
per_report <- per_report %>%
  mutate(y = ypos(stratum, population) + runif(n(), -0.11, 0.11))
XL <- c(-0.4, 1)
stopifnot(min(per_report$r, pooled$ci_low) >= XL[1], max(per_report$r, pooled$ci_high) <= XL[2])

fig3 <- ggplot() +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey45", linewidth = 0.35) +
  geom_point(data = per_report, aes(r, y, colour = population), size = 0.8, alpha = 0.3,
             stroke = 0, show.legend = FALSE) +
  geom_errorbar(data = pooled, aes(xmin = ci_low, xmax = ci_high, y = y, colour = population),
                width = 0, linewidth = 0.55, orientation = "y", show.legend = FALSE) +
  geom_point(data = pooled, aes(r, y, colour = population, fill = population,
                                shape = supported), size = 1.9, stroke = 0.6) +
  scale_shape_manual(values = c(`TRUE` = 21, `FALSE` = 21), guide = "none") +
  scale_colour_manual(values = POP_COL, labels = c(patient = "Patients", staff = "Staff")) +
  scale_fill_manual(values = POP_COL, guide = "none") +
  scale_x_continuous(limits = XL, breaks = seq(-0.4, 0.8, 0.4), labels = minus_lab,
                     expand = c(0, 0)) +
  scale_y_continuous(breaks = rev(seq_along(ROWS)), labels = OUTCOME_LABELS[ROWS],
                     expand = expansion(add = 0.55)) +
  guides(colour = guide_legend(override.aes = list(shape = 21, size = 1.9,
                                                   fill = unname(POP_COL)))) +
  labs(x = expression("Correlation equivalent, "*italic(r)), y = NULL) +
  theme_pub(base_size = 8, axis_title_size = 9) +
  theme(legend.position = "top", legend.justification = "left",
        legend.title = element_blank(), legend.margin = margin(b = -3),
        plot.margin = margin(4, 8, 4, 4))
# estimates that do not meet their standard are drawn with a white centre
fig3 <- fig3 +
  geom_point(data = filter(pooled, !supported), aes(r, y, colour = population),
             shape = 21, fill = "white", size = 1.9, stroke = 0.6, show.legend = FALSE)

save_fig(fig3, "fig3_consequence.png", "single_column", height_in = 3.7)

write_csv(pooled %>% arrange(population, match(stratum, ROWS)) %>%
            transmute(population, outcome_category = OUTCOME_LABELS[stratum], reports,
                      results = rows, r, ci_low, ci_high, p, q,
                      filled_symbol = supported),
          file.path(SRC_DIR, "fig3_pooled.csv"))
write_csv(per_report %>% arrange(population, match(stratum, ROWS), study_id) %>%
            transmute(population, outcome_category = OUTCOME_LABELS[stratum],
                      report_id = study_id, results, r_report = r),
          file.path(SRC_DIR, "fig3_reports.csv"))
