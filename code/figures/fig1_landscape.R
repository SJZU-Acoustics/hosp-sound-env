# =============================================================================
# Fig 1 -- Coverage of the 686 reports.
# (a) reports per country: the map panel output/figures/fig1a_geography.png,
#     placed unchanged (it carries its own panel tag and legend, with the
#     base-map credit in the caption; built by fig1a_geography.R when the base map is in data/basemap/);
# (b) reports per publication decade; (c) reports by World Bank income group;
# (d) outcome records by studied population.
# Panels b-d are drawn at 178 mm and appended below the map at the same pixel
# width, so the map pixels are not resampled.
# =============================================================================
source("code/plot_style.R")
suppressPackageStartupMessages(library(magick))

# ---- (b) reports per publication decade -----------------------------------------
yr <- eo("01_year_counts") %>%
  mutate(decade = floor(year_num / 10) * 10) %>%
  group_by(decade) %>% summarise(reports = sum(n), .groups = "drop") %>%
  mutate(decade_label = paste0(decade, "s"))
stopifnot(sum(yr$reports) == 686)

p_decade <- ggplot(yr, aes(factor(decade), reports)) +
  geom_col(fill = COL_PRIMARY, width = 0.72) +
  geom_text(aes(label = reports), vjust = -0.4, size = 7.5 / .pt, family = BASE_FAMILY) +
  scale_x_discrete(labels = yr$decade_label) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12)), breaks = seq(0, 400, 100)) +
  labs(x = "Publication decade", y = "Reports (n)") +
  theme_pub(base_size = 8, axis_title_size = 9) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1))

# ---- (c) income groups ------------------------------------------------------------
inc <- eo("08_income_counts") %>%
  mutate(income_group = sub(" income$", "", income),
         income_group = factor(income_group, levels = rev(c("High", "Upper middle",
                                                            "Lower middle", "Low"))),
         percent = 100 * n / sum(n)) %>%
  rename(reports = n)
stopifnot(sum(inc$reports) == 686)
# two reports do not state a country and are not shown
inc <- inc %>% filter(!is.na(income_group))
stopifnot(sum(inc$reports) == 684)

p_income <- ggplot(inc, aes(reports, income_group)) +
  geom_col(fill = COL_PRIMARY, width = 0.72) +
  geom_text(aes(label = sprintf("%d (%.1f%%)", reports, percent)), hjust = -0.08,
            size = 7.5 / .pt, family = BASE_FAMILY) +
  scale_x_continuous(expand = expansion(mult = c(0, 1.0)), breaks = seq(0, 400, 200)) +
  labs(x = "Reports (n)", y = "Income group") +
  theme_pub(base_size = 8, axis_title_size = 9)

# ---- (d) outcome records by studied population ---------------------------------------
POP_LABELS <- c(patient = "Patients", environment = "Sound environment", staff = "Staff",
                volunteer = "Volunteers", mixed = "Mixed groups", visitor = "Visitors",
                family = "Family members")
pop <- eo("01_effect_population_counts") %>%
  transmute(population = POP_LABELS[population], records = n) %>%
  arrange(records) %>%
  mutate(population = factor(population, levels = population))
stopifnot(!anyNA(pop$population), sum(pop$records) == 5158)

p_pop <- ggplot(pop, aes(records, population)) +
  geom_col(fill = COL_PRIMARY, width = 0.72) +
  geom_text(aes(label = format(records, big.mark = ",", trim = TRUE)), hjust = -0.12,
            size = 7.5 / .pt, family = BASE_FAMILY) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.33)), breaks = seq(0, 2000, 1000),
                     labels = label_comma()) +
  labs(x = "Outcome records (n)", y = NULL) +
  theme_pub(base_size = 8, axis_title_size = 9)

# ---- lower row at 178 mm, tags b-d ----------------------------------------------------
row <- (p_decade | p_income | p_pop) + plot_layout(widths = c(1.1, 1.05, 1)) +
  plot_annotation(tag_levels = list(c("b", "c", "d"))) &
  theme(plot.tag = element_text(size = 11, face = "bold", family = BASE_FAMILY, hjust = 0),
        plot.margin = margin(4, 6, 2, 4))
row_h <- 1.95
row_file <- tempfile(fileext = ".png")
ggsave(row_file, row, width = fig_width("double_column"), height = row_h, units = "in",
       dpi = 600, bg = "white")

# ---- append below the map panel ---------------------------------------------------------
map_file <- file.path(FIG_DIR, "fig1a_geography.png")
row_img <- image_read(row_file)
if (file.exists(map_file)) {
  map_img <- image_read(map_file)
  map_w <- image_info(map_img)$width
  if (image_info(row_img)$width != map_w)
    row_img <- image_extent(row_img, sprintf("%dx%d", map_w, image_info(row_img)$height),
                            gravity = "west", color = "white")
  fig1 <- image_append(c(map_img, row_img), stack = TRUE)
} else {
  message("  map panel not found: Fig. 1 is written with panels b-d only (see data/basemap/README.md)")
  fig1 <- row_img
}
out <- file.path(FIG_DIR, "fig1_landscape.png")
image_write(fig1, out, format = "png", density = "600x600")
info <- image_info(fig1)
message(sprintf("  wrote fig1_landscape.png (%d x %d px; %.2f x %.2f in at 600 dpi)",
                info$width, info$height, info$width / 600, info$height / 600))

write_csv(yr %>% select(decade = decade_label, reports), file.path(SRC_DIR, "fig1b.csv"))
write_csv(inc %>% transmute(income_group = as.character(income_group), reports,
                            percent = round(percent, 2)), file.path(SRC_DIR, "fig1c.csv"))
write_csv(pop %>% arrange(desc(records)) %>% mutate(population = as.character(population)),
          file.path(SRC_DIR, "fig1d.csv"))
read_csv(file.path(EXP_OUT, "fig1a_country_counts.csv"), show_col_types = FALSE) %>%
  select(country, reports, legend_class) %>%
  write_csv(file.path(SRC_DIR, "fig1a.csv"))
