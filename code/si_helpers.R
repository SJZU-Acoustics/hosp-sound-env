# =============================================================================
# Helpers shared by the Supplementary Information scripts: output folders,
# LaTeX escaping, number formats, the report-label key and the fragment writer.
# A fragment is a bare tabular (column specification, rules, rows). Tables that
# break across pages are longtables opened in the Supplementary Information
# source, and their fragments hold rows only. Captions, floats and font sizes
# are in that file.
# =============================================================================
source("code/plot_style.R")

SI_TAB_DIR <- OUT_DIR

# ---- LaTeX text ---------------------------------------------------------------
esc <- function(x) {
  x <- gsub("\\\\", "\\\\textbackslash{}", x)
  x <- gsub("([&%#_$])", "\\\\\\1", x)
  x <- gsub("~", "\\\\textasciitilde{}", x, fixed = FALSE)
  x <- gsub("\\^", "\\\\textasciicircum{}", x)
  x <- gsub("—", "---", x)
  x <- gsub("–", "--", x)
  x <- gsub("[‘’]", "'", x)
  x <- gsub("“", "``", x)
  x <- gsub("”", "''", x)
  x <- gsub("…", "\\\\ldots{}", x)
  x <- gsub("©", "\\\\textcopyright{}", x)
  x <- gsub("≥", "$\\\\geq$", x)
  x <- gsub("≤", "$\\\\leq$", x)
  x <- gsub("−", "$-$", x)
  x <- gsub("±", "$\\\\pm$", x)
  x <- gsub("×", "$\\\\times$", x)
  x <- gsub("µ|μ", "\\\\textmu{}", x)
  x <- gsub("°", "\\\\textdegree{}", x)
  x <- gsub("ǧ", "ğ", x)
  x
}

# ---- numbers --------------------------------------------------------------------
big    <- function(x) formatC(x, big.mark = ",", format = "d")
num    <- function(x, d = 2) {
  s <- formatC(x, digits = d, format = "f")
  s <- sub("^-0\\.0+$", sub("^-", "", formatC(0, digits = d, format = "f")), s)
  ifelse(is.na(x), "--", sub("^-", "$-$", s))
}
ci     <- function(lo, hi, d = 2) ifelse(is.na(lo) | is.na(hi), "--",
                                         sprintf("%s to %s", num(lo, d), num(hi, d)))
est_ci <- function(e, lo, hi, d = 2) ifelse(is.na(e), "--",
                                            sprintf("%s (%s)", num(e, d), ci(lo, hi, d)))
pval   <- function(p) {
  vapply(p, function(x) {
    if (is.na(x)) return("--")
    if (x < 0.001) return("$<$0.001")
    formatC(x, digits = 3, format = "f")
  }, character(1))
}
pct    <- function(a, b, d = 1) sprintf(paste0("%.", d, "f"), 100 * a / b)

# ---- report labels ---------------------------------------------------------------
REPORTS <- read_csv(file.path(DATA_CLEAN, "study_master.csv"), show_col_types = FALSE,
                    col_types = cols(.default = col_character()))
LABEL_KEY <- REPORTS %>% select(study_id, label)
stopifnot(nrow(LABEL_KEY) == 686, !anyDuplicated(LABEL_KEY$label))
report_label <- function(id) {
  out <- LABEL_KEY$label[match(id, LABEL_KEY$study_id)]
  stopifnot(!anyNA(out))
  out
}
REPORT_ORDER <- REPORTS$label[order(as.integer(REPORTS$list_order))]
label_rank <- function(label) {
  out <- match(label, REPORT_ORDER)
  stopifnot(!anyNA(out))
  out
}

# ---- table layouts ---------------------------------------------------------------
LAEQ <- "$L_{\\mathrm{Aeq}}$"
Lc   <- function(w) sprintf(">{\\raggedright\\arraybackslash\\hspace{0pt}}p{%s\\textwidth}", w)
mc   <- function(..., align = "r") sprintf("\\makecell[%s]{%s}", align, paste(..., sep = "\\\\"))
hdr  <- function(...) paste0(paste(..., sep = " & "), " \\\\")

SI_LAYOUT <- list(
  si_income_group = list(
    spec = "@{}lrrrr@{}",
    header = hdr("Income group", mc("Reports,", "$n$ (\\%)"), mc("Reports with", LAEQ),
                 mc(paste0("Median ", LAEQ, ","), "dB(A)"), mc("Interquartile range,", "dB(A)"))),
  si_pooled_level_selections = list(
    spec = "@{}lrll@{}",
    header = hdr("Functional unit", "Reports", mc("Pooled level, dB(A)", "(95\\% CI)", align = "l"),
                 mc("95\\% prediction", "interval, dB(A)", align = "l"))),
  si_joint_model = list(
    spec = "@{}lrrll@{}",
    header = hdr("Term", "Observations", "Reports", "Publication year only", "Jointly adjusted")),
  si_who_reference_comparisons = list(
    spec = "@{}lrrrrr@{}",
    header = hdr("Period", "Observations", "Reports", mc("Above", "reference,", "$n$ (\\%)"),
                 mc("Median", "level,", "dB(A)"), mc("Median above", "reference,", "dB"))),
  si_time_trend_specifications = list(
    spec = paste0("@{}", Lc(0.21), Lc(0.18), "rrclr@{}"),
    header = hdr("Specification", "Adjusted for", "Obs.", "Reports", "Years",
                 mc("Slope, dB per decade", "(95\\% CI)", align = "l"), "$p$")),
  si_measurement_conditions = list(
    spec = "@{}lrrrr@{}",
    header = c(" & \\multicolumn{2}{c}{Functional units analysed} & \\multicolumn{2}{c}{Jointly adjusted model} \\\\",
               "\\cmidrule(lr){2-3}\\cmidrule(l){4-5}",
               hdr("Measurement condition", "Observations, $n$ (\\%)", "Reports, $n$ (\\%)",
                   "Observations", "Reports"))),
  si_staff_personal_exposure = list(
    spec = "@{}lrrrr@{}",
    header = hdr("", "Observations", "Reports", mc("Median,", "dB(A)"),
                 mc("Interquartile range,", "dB(A)"))),
  si_questionnaire_evidence = list(
    spec = "@{}lrr@{}",
    header = hdr("", "Records", "Reports")),
  si_questionnaire_examples = list(
    spec = paste0("@{}", Lc(0.14), Lc(0.14), Lc(0.19), Lc(0.29), Lc(0.12), "@{}"),
    header = hdr("Domain", "Report", "Respondents", "Measure", "Value")),
  si_outcome_associations = list(
    spec = "@{}lrrlrr@{}",
    header = hdr("", "Reports", "Results", "$r$ (95\\% CI)", "$p$", "$q$")),
  si_level_change_after_intervention = list(
    spec = "@{}lrlrrr@{}",
    header = hdr("", "Reports", "Change, dB (95\\% CI)", "$I^{2}$, \\%", "$p$", "$q$")),
  si_outcomes_after_intervention = list(
    spec = "@{}lrrlrrr@{}",
    header = hdr("", "Reports", "Results", "$r$ (95\\% CI)", "$p$", "$q$",
                 mc("Reports favouring", "intervention /", "comparison"))),
  si_randomised_trials = list(
    spec = paste0("@{}", Lc(0.11), Lc(0.17), "r", Lc(0.23), Lc(0.14), Lc(0.21), "@{}"),
    header = hdr("Report", "Country and setting", "$n$", "Intervention tested",
                 "Room sound level", "Results by outcome category")),
  si_source_levels = list(
    spec = "@{}llrrrr@{}",
    header = hdr("Source category", "Metric", "Observations", "Reports", "Median, dB",
                 mc("Above 70 dB,", "$n$ (\\%)"))),
  si_sources_by_decade = list(
    spec = "@{}lrrrrrrrrrr@{}",
    header = hdr("Decade", "All", "Equipment", "Alarms", mc("Care", "activities"),
                 mc("Human", "vocal", "sounds"), mc("Impact", "events"),
                 mc("Unattributed", "sound", "events"), "Other",
                 mc("Ventilation", "and air", "conditioning"), mc("Not", "specified")))
)

# ---- writers ---------------------------------------------------------------------
emit <- function(rows, name) {
  lay <- SI_LAYOUT[[name]]
  out <- if (is.null(lay)) rows else
    c(sprintf("\\begin{tabular}{%s}", lay$spec), "\\toprule", lay$header, "\\midrule",
      rows, "\\bottomrule", "\\end{tabular}")
  writeLines(out, file.path(SI_TAB_DIR, paste0(name, ".tex")))
  message(sprintf("  %s.tex  (%d rows%s)", name, length(rows),
                  if (is.null(lay)) "" else ", bare tabular"))
}
src <- function(df, name) {
  write_csv(df, file.path(SRC_DIR, paste0("si_", name, ".csv")))
  invisible(df)
}
row <- function(...) paste0(paste(..., sep = " & "), " \\\\")
spaced <- function(rows) head(as.vector(rbind(rows, "\\addlinespace")), -1)
head_row <- function(text, ncol) sprintf("\\multicolumn{%d}{@{}l}{\\textit{%s}} \\\\", ncol, text)
