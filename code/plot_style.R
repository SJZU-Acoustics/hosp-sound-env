# =============================================================================
# plot_style.R -- Shared plot style, paths and label maps for the display items
# (global synthesis of hospital sound environments, 686 reports).
# A4 journal, single/double column, Helvetica 8-10 pt at print scale,
# left+bottom spines only, outward ticks, no grid, Okabe-Ito palette,
# PNG at 600 dpi, opaque white background. In-plot text is limited to
# statistical annotations and direct data labels; descriptions are in captions.
# Estimates are read from the analysis outputs; this file fits no model.
# =============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(patchwork)
  library(scales)
  library(ggtext)
})

# ---- Paths -------------------------------------------------------------------
FIG_DIR    <- "output/figures"
OUT_DIR    <- "output/tables"
SRC_DIR    <- "output/source-data"   # data behind each figure panel and table (CSV)
EXP_OUT    <- "intermediate"         # results of the analysis modules
DATA_CLEAN <- "intermediate/data"    # data tables read from the workbook
for (d in c(FIG_DIR, OUT_DIR, SRC_DIR)) dir.create(d, showWarnings = FALSE, recursive = TRUE)
eo <- function(f) read_csv(file.path(EXP_OUT, paste0(f, ".csv")), show_col_types = FALSE)

# ---- Width constants (mm -> in) ----------------------------------------------
WIDTH_MM  <- c(single_column = 85, double_column = 178)
mm2in     <- function(mm) as.numeric(mm) / 25.4
fig_width <- function(mode = "single_column") mm2in(WIDTH_MM[[mode]])

BASE_FAMILY <- "Helvetica"

# ---- Palette -------------------------------------------------------------------
okabe_ito <- c("#0072B2", "#E69F00", "#009E73", "#D55E00", "#56B4E9", "#CC79A7",
               "#F0E442", "#999999")
COL_PRIMARY  <- "#0072B2"   # hierarchical / primary estimates
COL_SECOND   <- "#E69F00"   # DL pools / secondary estimates
COL_PATIENT  <- "#0072B2"
COL_STAFF    <- "#D55E00"
COL_GOOD     <- "#009E73"
SEQ_LOW  <- "#D6E6F2"       # sequential ramp for count/score fills
SEQ_HIGH <- "#0072B2"

# ---- Label maps -----------------------------------------------------------------
UNIT_LABELS <- c(
  patient_room  = "Patient room",   operating_room = "Operating room",
  icu           = "ICU",            nicu           = "NICU",
  ed            = "Emergency department", waiting_area = "Waiting area",
  corridor      = "Corridor",       pacu           = "PACU",
  delivery_room = "Delivery room",  pharmacy       = "Pharmacy",
  other_space   = "Other space",    ward           = "Ward nursing station",
  clinic        = "Clinic",         step_down_unit = "Step-down unit")

SPACE_GROUP_LABELS <- c(
  "Patient/Ward"         = "Patient rooms and wards",
  "Critical Care"        = "Critical care",
  "Operating/Procedure"  = "Operating and procedure rooms",
  "Emergency/Ambulatory" = "Emergency and ambulatory care",
  "Public/Transition"    = "Public and circulation areas",
  "Support Services"     = "Support services",
  "Other"                = "Other")

OUTCOME_LABELS <- c(
  overall = "All outcomes", sleep = "Sleep", psychological = "Psychological",
  clinical = "Clinical", physiological = "Physiological",
  behavioural = "Behavioural", occupational = "Occupational")

ITYPE_LABELS <- c(
  multicomponent_bundle = "Combined programmes",
  acoustic_treatment    = "Built environment",
  behavioural_protocol  = "Behaviour alone",
  device_ppe            = "Personal devices",
  unspecified           = "Not specified")

DESIGN_LABELS <- c(
  randomised = "Randomised trials", "non-randomised" = "Non-randomised reports")

SOURCE_LABELS <- c(
  impact_event = "Impact events", human = "Human vocal sounds", equipment = "Equipment",
  activity = "Activities", alarm = "Alarms",
  hvac = "Ventilation and air conditioning",
  event_evidence = "Unattributed sound events", other = "Other",
  unknown = "Not specified")

# ---- Reusable theme -------------------------------------------------------------
theme_pub <- function(base_size = 9, axis_title_size = 10) {
  theme_classic(base_size = base_size, base_family = BASE_FAMILY) %+replace%
    theme(
      axis.line         = element_line(colour = "black", linewidth = 0.4),
      axis.ticks        = element_line(colour = "black", linewidth = 0.4),
      axis.ticks.length = unit(0.09, "cm"),
      axis.title        = element_text(size = axis_title_size, colour = "black"),
      axis.title.x      = element_text(margin = margin(t = 2.5)),
      axis.title.y      = element_text(margin = margin(r = 2.5), angle = 90),
      axis.text         = element_text(size = base_size, colour = "black"),
      legend.text       = element_text(size = base_size),
      legend.title      = element_text(size = base_size, colour = "black"),
      legend.key        = element_blank(),
      legend.key.size   = unit(0.32, "cm"),
      legend.background = element_blank(),
      legend.margin     = margin(0, 0, 0, 0),
      legend.box.spacing = unit(2, "pt"),
      panel.grid        = element_blank(),
      plot.title        = element_blank(),
      plot.background   = element_rect(fill = "white", colour = NA),
      panel.background  = element_rect(fill = "white", colour = NA),
      plot.tag          = element_text(size = axis_title_size + 1, face = "bold",
                                       family = BASE_FAMILY, hjust = 0),
      strip.background  = element_blank(),
      strip.text        = element_text(size = base_size, colour = "black")
    )
}

add_tags <- function(p, size = 11) {
  p + plot_annotation(tag_levels = "a") &
    theme(plot.tag = element_text(size = size, face = "bold",
                                  family = BASE_FAMILY, hjust = 0))
}

# ---- Saver ----------------------------------------------------------------------
save_fig <- function(plot, file, width_mode = "double_column",
                     height_in = NULL, aspect = 0.62, dir = FIG_DIR) {
  w <- fig_width(width_mode)
  h <- if (is.null(height_in)) w * aspect else height_in
  path <- file.path(dir, file)
  ggsave(path, plot, width = w, height = h, units = "in", dpi = 600, bg = "white")
  message(sprintf("  wrote %-32s (%.2f x %.2f in)", file, w, h))
  invisible(path)
}

# ---- Small helpers ----------------------------------------------------------------
fmt_p <- function(p) ifelse(p < 0.001, "italic(p) < 0.001",
                            paste0("italic(p) == ", formatC(p, digits = 3, format = "f")))

