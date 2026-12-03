# =============================================================================
# Fig 4 -- Noise-reducing interventions.
# (a) change in sound level after intervention (after minus before), pooled over
#     all reports and by intervention category, with the trim-and-fill-adjusted
#     overall estimate; small points: one change per report;
# (b) outcomes after intervention by outcome category, patients and staff;
# (c) patient outcomes by design and by intervention category.
# In b and c, positive r means the outcome favours the intervention; small
# points are one value per report (hyperbolic tangent of the mean Fisher z).
# Filled symbol: overall estimates with p < 0.05; estimates within a set of
# categories with Benjamini-Hochberg q < 0.05 across that set.
# =============================================================================
source("code/plot_style.R")

minus_fmt <- function(digits) function(x)
  gsub("-", "−", formatC(x, format = "f", digits = digits), fixed = TRUE)
POP_COL <- c(patient = COL_PATIENT, staff = COL_STAFF)
theme4 <- function() theme_pub(base_size = 8, axis_title_size = 9) +
  theme(axis.text.y = element_text(lineheight = 0.85), plot.margin = margin(4, 9, 4, 3))

# ---- (a) change in sound level ---------------------------------------------------------
eff  <- eo("15A_intervention_effects_full")
cat4 <- eo("24A_intervention_family_fdr")
conc <- eo("26_concentration_check") %>% filter(set == "level change, all studies")
bias <- eo("16_intervention_pubbias") %>% deframe()
stopifnot(nrow(eff) == 65, conc$k == 65,
          setequal(cat4$intervention_type, setdiff(unique(eff$type), "unspecified")),
          all(cat4$k == as.integer(table(eff$type)[cat4$intervention_type])))

A_ROWS <- c("overall", "adjusted", "multicomponent_bundle", "acoustic_treatment",
            "behavioural_protocol", "device_ppe")
wrap12 <- function(x) setNames(str_wrap(x, width = 12), names(x))
A_LABS <- c(overall = "All reports", adjusted = "All reports,\ntrim-and-fill",
            wrap12(ITYPE_LABELS[A_ROWS[3:6]]))
ya <- function(row) length(A_ROWS) + 1 - match(row, A_ROWS)
pool_a <- bind_rows(
  tibble(row = "overall", k = conc$k, estimate = conc$estimate, ci_low = conc$ci_low,
         ci_high = conc$ci_high, supported = conc$ci_high < 0 | conc$ci_low > 0, mark = "pooled"),
  tibble(row = "adjusted", k = NA, estimate = bias[["trimfill_adjusted"]], ci_low = NA,
         ci_high = NA, supported = NA, mark = "adjusted"),
  cat4 %>% transmute(row = intervention_type, k, estimate = pooled, ci_low, ci_high,
                     supported = q < 0.05, mark = "pooled", q)) %>%
  mutate(y = ya(row))
set.seed(13)
pts_a <- bind_rows(eff %>% mutate(row = "overall"),
                   eff %>% filter(type != "unspecified") %>% mutate(row = type)) %>%
  mutate(y = ya(row) + runif(n(), -0.2, 0.2))
XA <- c(-20, 5)
stopifnot(min(pts_a$yi, pool_a$ci_low, na.rm = TRUE) >= XA[1],
          max(pts_a$yi, pool_a$ci_high, na.rm = TRUE) <= XA[2])

p_level <- ggplot() +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey45", linewidth = 0.35) +
  geom_point(data = pts_a, aes(yi, y), size = 0.8, alpha = 0.3, stroke = 0,
             colour = COL_PRIMARY) +
  geom_errorbar(data = filter(pool_a, mark == "pooled"),
                aes(xmin = ci_low, xmax = ci_high, y = y), width = 0, linewidth = 0.55,
                colour = COL_PRIMARY, orientation = "y") +
  geom_point(data = filter(pool_a, mark == "pooled"),
             aes(estimate, y, fill = supported), shape = 21, size = 1.9, stroke = 0.6,
             colour = COL_PRIMARY) +
  geom_point(data = filter(pool_a, mark == "adjusted"), aes(estimate, y), shape = 23,
             size = 1.9, stroke = 0.6, colour = COL_PRIMARY, fill = "white") +
  scale_fill_manual(values = c(`TRUE` = COL_PRIMARY, `FALSE` = "white"), guide = "none") +
  scale_x_continuous(limits = XA, breaks = seq(-20, 0, 10), labels = minus_fmt(0),
                     expand = c(0, 0)) +
  scale_y_continuous(breaks = ya(A_ROWS), labels = A_LABS[A_ROWS],
                     expand = expansion(add = 0.55)) +
  labs(x = "Change in sound level (dB)", y = NULL) +
  theme4()

# ---- outcomes after intervention: pooled estimates and report-level values ----------------
io_pool <- eo("26_intervention_outcomes_pooled") %>%
  mutate(supported = ifelse(by == "overall", p < 0.05, q < 0.05))
io_rows <- eo("26_intervention_outcome_effects") %>% mutate(z = atanh(r_equiv))
per_report <- function(var, label) {
  d <- if (label == "overall") mutate(io_rows, stratum = "overall") else
    mutate(io_rows, stratum = .data[[var]])
  d %>% group_by(population = population_norm, by = label, stratum, study_id) %>%
    summarise(r = tanh(mean(z)), results = n(), .groups = "drop")
}
io_rep <- bind_rows(per_report(NA, "overall"), per_report("oc", "outcome family"),
                    per_report("family", "intervention family"), per_report("design", "design"))
chk <- io_rep %>% group_by(population, by, stratum) %>%
  summarise(reports = n(), rows = sum(results), .groups = "drop") %>%
  inner_join(io_pool %>% select(population, by, stratum, reports_p = reports, rows_p = rows),
             by = c("population", "by", "stratum"))
stopifnot(nrow(chk) == nrow(io_pool), all(chk$reports == chk$reports_p),
          all(chk$rows == chk$rows_p))

forest_r <- function(pool, reps, breaks, labels, XL) {
  stopifnot(min(reps$r, pool$ci_low) >= XL[1], max(reps$r, pool$ci_high) <= XL[2])
  ggplot() +
    geom_vline(xintercept = 0, linetype = "dashed", colour = "grey45", linewidth = 0.35) +
    geom_point(data = reps, aes(r, y, colour = population), size = 0.8, alpha = 0.3,
               stroke = 0) +
    geom_errorbar(data = pool, aes(xmin = ci_low, xmax = ci_high, y = y, colour = population),
                  width = 0, linewidth = 0.55, orientation = "y") +
    geom_point(data = pool, aes(r, y, colour = population, shape = marker,
                                fill = ifelse(supported, population, "open")),
               size = 1.9, stroke = 0.6) +
    scale_colour_manual(values = POP_COL, labels = c(patient = "Patients", staff = "Staff")) +
    scale_fill_manual(values = c(POP_COL, open = "white"), guide = "none") +
    scale_shape_manual(values = c(circle = 21, square = 22), guide = "none") +
    scale_x_continuous(limits = XL, breaks = seq(-0.4, 0.8, 0.4), labels = minus_fmt(1),
                       expand = c(0, 0)) +
    scale_y_continuous(breaks = breaks, labels = labels, expand = expansion(add = 0.55)) +
    labs(x = expression("Correlation equivalent, "*italic(r)), y = NULL) +
    theme4()
}
XR <- c(-0.4, 1)

# ---- (b) by outcome category, patients and staff ----------------------------------------
B_ROWS <- c("overall", "sleep", "psychological", "physiological", "clinical", "behavioural",
            "occupational")
sel_b <- function(d) d %>% filter(by %in% c("overall", "outcome family")) %>%
  semi_join(io_pool, by = c("population", "by", "stratum"))
pool_b <- sel_b(io_pool)
stopifnot(all(pool_b$stratum %in% B_ROWS))
both_b <- pool_b %>% count(stratum) %>% filter(n == 2) %>% pull(stratum)
OFFSET <- c(patient = 0.19, staff = -0.19)
yb <- function(stratum, population)
  (length(B_ROWS) + 1 - match(stratum, B_ROWS)) + ifelse(stratum %in% both_b, OFFSET[population], 0)
set.seed(13)
pool_b <- pool_b %>% mutate(y = yb(stratum, population), marker = "circle")
rep_b  <- sel_b(io_rep) %>% mutate(y = yb(stratum, population) + runif(n(), -0.11, 0.11))

p_outcome <- forest_r(pool_b, rep_b, rev(seq_along(B_ROWS)), OUTCOME_LABELS[B_ROWS], XR) +
  guides(colour = guide_legend(override.aes = list(shape = 21, size = 1.9, alpha = 1,
                                                   fill = unname(POP_COL), linetype = 0))) +
  theme(legend.position = "top", legend.justification = "left",
        legend.title = element_blank(), legend.margin = margin(b = -4))

# ---- (c) patients, by design and by intervention category ---------------------------------
C_ROWS <- c("randomised", "non-randomised", "multicomponent_bundle", "device_ppe",
            "behavioural_protocol", "acoustic_treatment")
C_LABS <- c(randomised = "Randomised\ntrials", "non-randomised" = "Non-randomised\nreports",
            wrap12(ITYPE_LABELS[C_ROWS[3:6]]))
C_Y <- c(randomised = 6.6, "non-randomised" = 5.6, multicomponent_bundle = 4,
         device_ppe = 3, behavioural_protocol = 2, acoustic_treatment = 1)
sel_c <- function(d) d %>% filter(population == "patient",
                                  by %in% c("design", "intervention family"))
pool_c <- sel_c(io_pool) %>%
  mutate(y = C_Y[stratum], marker = ifelse(stratum == "randomised", "square", "circle"))
# intervention categories with too few reports for a pooled estimate keep their report values
rep_c <- sel_c(io_rep) %>% filter(stratum %in% C_ROWS)
set.seed(13)
rep_c <- rep_c %>% mutate(y = C_Y[stratum] + runif(n(), -0.2, 0.2))
stopifnot(all(pool_c$stratum %in% C_ROWS), setequal(unique(rep_c$stratum), C_ROWS))

p_design <- forest_r(pool_c, rep_c, unname(C_Y[C_ROWS]), C_LABS[C_ROWS], XR) +
  theme(legend.position = "none")

# ---- assemble ---------------------------------------------------------------------------------
fig4 <- wrap_plots(p_level, p_outcome, p_design, ncol = 3, widths = c(1, 1, 1))
fig4 <- add_tags(fig4)
save_fig(fig4, "fig4_response.png", "double_column", height_in = 3.4)

# ---- source data ---------------------------------------------------------------------------------
write_csv(pool_a %>% transmute(row = gsub("\n", " ", A_LABS[row]), reports = k,
                               change_db = estimate, ci_low, ci_high, q,
                               filled_symbol = supported),
          file.path(SRC_DIR, "fig4a_pooled.csv"))
write_csv(eff %>% arrange(type, study_id) %>%
            transmute(report_id = study_id, intervention_category = ITYPE_LABELS[type],
                      change_db = yi, sampling_variance = vi),
          file.path(SRC_DIR, "fig4a_reports.csv"))
out_pool <- function(d, labs) d %>%
  transmute(population, row = gsub("\n", " ", labs[stratum]), reports, results = rows, r,
            ci_low, ci_high, p, q, filled_symbol = supported)
out_rep <- function(d, labs) d %>% arrange(population, stratum, study_id) %>%
  transmute(population, row = gsub("\n", " ", labs[stratum]), report_id = study_id, results,
            r_report = r)
write_csv(out_pool(pool_b %>% arrange(population, match(stratum, B_ROWS)), OUTCOME_LABELS),
          file.path(SRC_DIR, "fig4b_pooled.csv"))
write_csv(out_rep(rep_b, OUTCOME_LABELS), file.path(SRC_DIR, "fig4b_reports.csv"))
write_csv(out_pool(pool_c %>% arrange(match(stratum, C_ROWS)), C_LABS),
          file.path(SRC_DIR, "fig4c_pooled.csv"))
write_csv(out_rep(rep_c, C_LABS), file.path(SRC_DIR, "fig4c_reports.csv"))
