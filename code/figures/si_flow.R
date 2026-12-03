# =============================================================================
# Supplementary Fig. S1 -- PRISMA 2020 flow of records and reports.
# Counts are read from the selection_flow sheet of the workbook.
# =============================================================================
source("code/plot_style.R")

SI_FIG_DIR <- FIG_DIR

cnt <- read_csv(file.path(DATA_CLEAN, "selection_flow.csv"), show_col_types = FALSE)
write_csv(cnt, file.path(SRC_DIR, "si_flow_counts.csv"))
n   <- function(item) format(cnt$n[cnt$item == item], big.mark = ",")
stopifnot(all(c("identified_wos", "identified_scopus", "screened", "included") %in% cnt$item))
reasons <- cnt %>% filter(str_starts(item, "reason: ")) %>%
  mutate(lab = sprintf("%s, %s", str_remove(item, "^reason: "),
                       formatC(n, big.mark = ",", format = "d")))

box <- function(x, y, w, h, label, size = 8.5, hjust = 0.5) {
  tx <- if (hjust == 0) x - w / 2 + 0.12 else x
  list(annotate("rect", xmin = x - w / 2, xmax = x + w / 2, ymin = y - h / 2,
                ymax = y + h / 2, fill = "white", colour = "black", linewidth = 0.4),
       annotate("text", x = tx, y = y, label = label, size = size / .pt, hjust = hjust,
                family = BASE_FAMILY, lineheight = 1.08))
}
arrow_v <- function(x, y0, y1) {
  annotate("segment", x = x, xend = x, y = y0, yend = y1, linewidth = 0.4, colour = "black",
           arrow = arrow(length = unit(0.15, "cm"), type = "closed"))
}
arrow_h <- function(x0, x1, y) {
  annotate("segment", x = x0, xend = x1, y = y, yend = y, linewidth = 0.4, colour = "black",
           arrow = arrow(length = unit(0.15, "cm"), type = "closed"))
}
stage <- function(y0, y1, label) {
  list(annotate("rect", xmin = 0.05, xmax = 0.55, ymin = y0, ymax = y1,
                fill = "grey88", colour = NA),
       annotate("text", x = 0.30, y = (y0 + y1) / 2, label = label, angle = 90,
                size = 8.5 / .pt, family = BASE_FAMILY, fontface = "bold"))
}

MX <- 3.25; MW <- 4.5   # main column
SX <- 8.15; SW <- 4.5   # side column
yI <- 11.0; yS <- 8.9; yR <- 6.8; yA <- 4.7; yInc <- 1.2

flow <- ggplot() +
  stage(10.15, 11.85, "Identification") +
  stage(2.3, 9.95, "Screening") +
  stage(0.65, 1.75, "Included") +
  box(MX, yI, MW, 1.45,
      sprintf("Records identified (n = %s)\nWeb of Science Core Collection, %s\nScopus, %s",
              n("identified_total"), n("identified_wos"), n("identified_scopus"))) +
  box(SX, yI, SW, 0.9,
      sprintf("Duplicate records removed\nbefore screening (n = %s)", n("duplicates_removed"))) +
  box(MX, yS, MW, 0.9, sprintf("Records screened\n(n = %s)", n("screened"))) +
  box(SX, yS, SW, 1.25,
      sprintf("Records excluded (n = %s)\non title, %s\non abstract, %s",
              format(cnt$n[cnt$item == "excluded_title"] + cnt$n[cnt$item == "excluded_abstract"],
                     big.mark = ","), n("excluded_title"), n("excluded_abstract"))) +
  box(MX, yR, MW, 0.9, sprintf("Reports sought for retrieval\n(n = %s)", n("sought"))) +
  box(SX, yR, SW, 0.9, sprintf("Reports not retrieved\n(n = %s)", n("not_retrieved"))) +
  box(MX, yA, MW, 0.9, sprintf("Reports assessed for eligibility\n(n = %s)", n("assessed"))) +
  box(SX, yA - 0.55, SW, 3.0,
      paste0(sprintf("Reports excluded (n = %s)\n", n("excluded_full_text")),
             paste(reasons$lab, collapse = "\n")), hjust = 0) +
  box(MX, yInc, MW, 0.9, sprintf("Reports included in the synthesis\n(n = %s)", n("included"))) +
  arrow_v(MX, yI - 0.725, yS + 0.45) +
  arrow_v(MX, yS - 0.45, yR + 0.45) +
  arrow_v(MX, yR - 0.45, yA + 0.45) +
  arrow_v(MX, yA - 0.45, yInc + 0.45) +
  arrow_h(MX + MW / 2, SX - SW / 2, yI) +
  arrow_h(MX + MW / 2, SX - SW / 2, yS) +
  arrow_h(MX + MW / 2, SX - SW / 2, yR) +
  arrow_h(MX + MW / 2, SX - SW / 2, yA) +
  scale_x_continuous(limits = c(0, 10.5), expand = c(0, 0)) +
  scale_y_continuous(limits = c(0.5, 12), expand = c(0, 0)) +
  theme_void(base_family = BASE_FAMILY) +
  theme(plot.background = element_rect(fill = "white", colour = NA))

save_fig(flow, "prisma_flow.png", "double_column", height_in = 5.6, dir = SI_FIG_DIR)
