# =============================================================================
# load_data.R -- read the data workbook and write its sheets as CSV files to
# intermediate/data/, where the analysis modules and display scripts read them.
#
# Input  : the workbook in data/ (see data/README.md)
# Output : intermediate/data/<sheet>.csv, one file per data sheet
#
# Cells are read as text and written unchanged; each script infers column types
# when it reads the CSV files.
# =============================================================================
suppressPackageStartupMessages({ library(readxl); library(readr) })

xlsx <- list.files("data", pattern = "\\.xlsx$", full.names = TRUE)
if (length(xlsx) == 0L)
  stop("No .xlsx file in data/. Download the workbook from Mendeley Data ",
       "(https://doi.org/10.17632/yc7hrhn4hd) and place it in data/. See data/README.md.")
if (length(xlsx) > 1L)
  stop("More than one .xlsx file in data/; keep only the data workbook.")

sheets <- c("study_master", "space_noise", "measurement_context", "source_profile",
            "effect_outcomes", "personal_dose", "spectral_evidence", "perception_evidence",
            "selection_flow")
dir.create("intermediate/data", recursive = TRUE, showWarnings = FALSE)

for (s in sheets) {
  df <- read_excel(xlsx, sheet = s, col_types = "text", trim_ws = FALSE, .name_repair = "minimal")
  write_csv(df, file.path("intermediate/data", paste0(s, ".csv")), na = "")
  message(sprintf("  %-20s %6d rows x %3d columns", s, nrow(df), ncol(df)))
}
