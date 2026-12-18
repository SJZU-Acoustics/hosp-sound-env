# =============================================================================
# Fig 2 -- Sound levels in hospital spaces.
# (a) LAeq by functional unit: hierarchical-model estimates and 95% CI;
# (b) ward nights: every eligible eight-hour night LAeq observation, one row
#     per report, against 30 (WHO ward value), 40 and 45 dB(A);
# (c) report-median LAeq against publication year with the fitted line;
# (d) differences within one measurement window: LAmax - LAeq and L10 - L90
#     by space group.
# =============================================================================
source("code/plot_style.R")

minus <- function(x) gsub("-", "−", x, fixed = TRUE)
lab_num <- function(x) minus(format(x, trim = TRUE))

# ---- (a) functional units ----------------------------------------------------------
lg <- eo("21_hierarchical_vs_dl") %>%
  mutate(unit_lab = UNIT_LABELS[unit]) %>%
  arrange(hier_est) %>%
  mutate(unit_lab = factor(unit_lab, levels = unit_lab))
stopifnot(nrow(lg) == 14, !anyNA(lg$unit_lab))
XA <- c(48, 70)
stopifnot(min(lg$hier_ci_low) >= XA[1], max(lg$hier_ci_high) <= XA[2])

p_units <- ggplot(lg, aes(y = unit_lab)) +
  geom_errorbar(aes(xmin = hier_ci_low, xmax = hier_ci_high), width = 0,
                linewidth = 0.45, colour = COL_PRIMARY, orientation = "y") +
  geom_point(aes(x = hier_est), size = 1.7, colour = COL_PRIMARY) +
  scale_x_continuous(limits = XA, breaks = seq(50, 70, 5), expand = c(0, 0)) +
  labs(x = expression(italic(L)[plain("Aeq")]~"(dB(A))"), y = NULL) +
  theme_pub(base_size = 8, axis_title_size = 9)

# ---- (b) ward nights ------------------------------------------------------------------
wn <- eo("10A_reference_observations") %>%
  filter(who_setting == "ward_room", period == "night", metric == "LAeq",
         comparison == "room and protocol matched")
stopifnot(nrow(wn) == 55, n_distinct(wn$study_id) == 10, all(wn$level > 30),
          sum(wn$level > 40) == 51, sum(wn$level > 45) == 34,
          isTRUE(all.equal(median(wn$level), 47.1)))
ord <- wn %>% group_by(study_id) %>%
  summarise(report_median = median(level), .groups = "drop") %>%
  arrange(report_median) %>% mutate(report = row_number())
wn <- wn %>% left_join(ord, by = "study_id")
XB <- c(28, 64)
stopifnot(min(wn$level) >= XB[1], max(wn$level) <= XB[2])

set.seed(13)
p_ward <- ggplot(wn, aes(level, report)) +
  geom_vline(xintercept = 30, linetype = "solid", colour = "grey35", linewidth = 0.4) +
  geom_vline(xintercept = 40, linetype = "dashed", colour = "grey35", linewidth = 0.4) +
  geom_vline(xintercept = 45, linetype = "dotted", colour = "grey35", linewidth = 0.45) +
  geom_vline(xintercept = median(wn$level), colour = COL_SECOND, linewidth = 0.6) +
  geom_point(position = position_jitter(width = 0, height = 0.25), size = 1.3,
             shape = 21, fill = COL_PRIMARY, colour = "white", stroke = 0.15, alpha = 0.85) +
  scale_x_continuous(limits = XB, breaks = seq(30, 60, 10), expand = c(0, 0)) +
  scale_y_continuous(breaks = 1:11, labels = NULL, expand = expansion(add = 0.6)) +
  labs(x = expression("Night "*italic(L)[plain("Aeq")]~"(dB(A))"), y = "Report") +
  theme_pub(base_size = 8, axis_title_size = 9)

# ---- (c) publication year ----------------------------------------------------------------
sn <- read_csv(file.path(DATA_CLEAN, "space_noise.csv"), show_col_types = FALSE,
               guess_max = 50000)
sm <- read_csv(file.path(DATA_CLEAN, "study_master.csv"), show_col_types = FALSE)
med <- sn %>%
  filter(strict_laeq, laeq_db_flag == "exact", between(laeq_db_mid, 20, 130)) %>%
  left_join(select(sm, study_id, year_num), by = "study_id") %>%
  group_by(study_id, year_num) %>%
  summarise(level = median(laeq_db_mid), observations = n(), .groups = "drop") %>%
  mutate(decade = (year_num - 2000) / 10)
fit <- lm(level ~ decade, data = med)
tm <- eo("27_model_coefficients") %>% filter(model == "all_report_medians", term == "decade")
stopifnot(nrow(med) == 209, sum(med$observations) == 3498, range(med$year_num) == c(1982, 2027),
          isTRUE(all.equal(unname(coef(fit)["decade"]), tm$estimate, tolerance = 1e-10)),
          isTRUE(all.equal(unname(confint(fit)["decade", ]), c(tm$ci_low, tm$ci_high),
                           tolerance = 1e-10)))
grid <- tibble(year_num = seq(1982, 2027, by = 0.5), decade = (year_num - 2000) / 10)
band <- bind_cols(grid, as_tibble(predict(fit, grid, interval = "confidence")))
YC <- c(30, 90)
stopifnot(min(med$level) >= YC[1], max(med$level) <= YC[2],
          min(band$lwr) >= YC[1], max(band$upr) <= YC[2])

p_time <- ggplot(med, aes(year_num, level)) +
  geom_point(size = 0.9, colour = COL_PRIMARY, alpha = 0.45, stroke = 0) +
  geom_ribbon(data = band, aes(y = fit, ymin = lwr, ymax = upr), fill = "grey40", alpha = 0.25) +
  geom_line(data = band, aes(y = fit), colour = "black", linewidth = 0.5) +
  scale_x_continuous(limits = c(1980, 2028), breaks = seq(1980, 2020, 10), expand = c(0, 0)) +
  scale_y_continuous(limits = YC, breaks = seq(30, 90, 10), expand = c(0, 0)) +
  labs(x = "Publication year",
       y = expression("Report-median "*italic(L)[plain("Aeq")]~"(dB(A))")) +
  theme_pub(base_size = 8, axis_title_size = 9)

# ---- (d) differences within one measurement window ----------------------------------------
pr <- eo("28_same_window_pairs")
ms <- eo("28_metric_summary")
chk <- pr %>% group_by(metric) %>%
  summarise(n = n(), reports = n_distinct(study_id), med = median(db), .groups = "drop")
stopifnot(chk$n[chk$metric == "LAmax_minus_LAeq"] == 909,
          chk$reports[chk$metric == "LAmax_minus_LAeq"] == 63,
          chk$n[chk$metric == "L10_minus_L90"] == 251,
          chk$reports[chk$metric == "L10_minus_L90"] == 23,
          isTRUE(all.equal(chk$med, ms$median_db[match(paste("All", chk$metric),
                                                      paste(ms$space_group, ms$metric))])))
grp_n <- pr %>% count(space_group, metric, name = "n_group")
grp_order <- pr %>% filter(metric == "LAmax_minus_LAeq") %>%
  group_by(space_group) %>% summarise(m = median(db), .groups = "drop") %>% arrange(m) %>%
  mutate(row = row_number())
wrap_lab <- function(x) str_wrap(x, width = 18)
OFFSET <- c(LAmax_minus_LAeq = 0.2, L10_minus_L90 = -0.2)
set.seed(13)
pr <- pr %>% left_join(grp_n, by = c("space_group", "metric")) %>%
  left_join(grp_order %>% select(space_group, row), by = "space_group") %>%
  mutate(y_box = row + OFFSET[metric],
         y_pt  = y_box + runif(n(), -0.13, 0.13))
stopifnot(!anyNA(pr$row))
XD <- c(0, 60)
stopifnot(min(pr$db) >= XD[1], max(pr$db) <= XD[2])
MET_COL <- c(LAmax_minus_LAeq = COL_PRIMARY, L10_minus_L90 = COL_SECOND)
MET_LAB <- c(expression(italic(L)[plain("Amax")] - italic(L)[plain("Aeq")]),
             expression(italic(L)[10] - italic(L)[90]))

# Groups with fewer than ten pairs are shown as points only.
p_window <- ggplot(pr, aes(x = db, colour = metric, fill = metric)) +
  geom_point(aes(y = y_pt, size = n_group < 10, alpha = n_group < 10), stroke = 0) +
  geom_boxplot(data = filter(pr, n_group >= 10),
               aes(y = y_box, group = interaction(space_group, metric)),
               orientation = "y", width = 0.32, outlier.shape = NA, linewidth = 0.35,
               alpha = 0.2, colour = "black") +
  scale_size_manual(values = c(`TRUE` = 1.1, `FALSE` = 0.5), guide = "none") +
  scale_alpha_manual(values = c(`TRUE` = 0.9, `FALSE` = 0.4), guide = "none") +
  scale_colour_manual(values = MET_COL, breaks = names(MET_COL), labels = MET_LAB) +
  scale_fill_manual(values = MET_COL, breaks = names(MET_COL), labels = MET_LAB) +
  scale_x_continuous(limits = XD, breaks = seq(0, 60, 10), expand = c(0, 0)) +
  scale_y_continuous(breaks = grp_order$row,
                     labels = wrap_lab(SPACE_GROUP_LABELS[grp_order$space_group]),
                     expand = expansion(add = 0.5)) +
  guides(colour = guide_legend(override.aes = list(size = 1.8, alpha = 1)), fill = "none") +
  labs(x = "Level difference (dB)", y = NULL) +
  theme_pub(base_size = 8, axis_title_size = 9) +
  theme(legend.position = "top", legend.justification = "left",
        legend.title = element_blank(), legend.margin = margin(b = -2),
        axis.text.y = element_text(lineheight = 0.85))

# ---- assemble ---------------------------------------------------------------------------------
fig2 <- wrap_plots(p_units, free(p_ward, type = "label"), free(p_time, type = "label"), p_window,
                   ncol = 2, heights = c(1, 1.1))
fig2 <- add_tags(fig2)
save_fig(fig2, "fig2_state.png", "double_column", height_in = 6.3)

# ---- source data ---------------------------------------------------------------------------------
write_csv(lg %>% arrange(desc(hier_est)) %>%
            transmute(unit = as.character(unit_lab), laeq_estimate_dba = hier_est,
                      ci_low = hier_ci_low, ci_high = hier_ci_high),
          file.path(SRC_DIR, "fig2a.csv"))
write_csv(wn %>% arrange(report, level) %>%
            transmute(report_row = report, report_id = study_id, night_laeq_dba = level),
          file.path(SRC_DIR, "fig2b.csv"))
write_csv(med %>% arrange(year_num, study_id) %>%
            transmute(report_id = study_id, publication_year = year_num,
                      report_median_laeq_dba = level, observations),
          file.path(SRC_DIR, "fig2c.csv"))
write_csv(pr %>% arrange(metric, space_group, study_id) %>%
            transmute(report_id = study_id, space_group = SPACE_GROUP_LABELS[space_group],
                      difference = as.character(metric), difference_db = db),
          file.path(SRC_DIR, "fig2d.csv"))
