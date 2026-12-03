# =============================================================================
# 02  Two-stage random-effects pool of LAeq by functional unit.
#     Stage 1: within each report and unit, the inverse-variance weighted mean
#     of the observations that give a standard deviation and a number of
#     measurements. Stage 2: DerSimonian-Laird pool across reports, for units
#     with at least three such reports.
#     The pool is run on verified LAeq (primary) and again with any printed
#     central level admitted.
# =============================================================================
source("code/helpers.R")
suppressMessages(library(metafor))

sn <- read_csv(file.path(DATA_CLEAN, "space_noise.csv"), show_col_types = FALSE)

norm_chr <- function(x) { x <- str_to_lower(str_trim(as.character(x))); ifelse(is.na(x) | x == "", "unknown", x) }

space_all <- sn %>%
  mutate(laeq = suppressWarnings(as.numeric(laeq_db_mid)),
         sd   = suppressWarnings(as.numeric(laeq_sd_db_mid)),
         nm   = suppressWarnings(as.numeric(n_measurements_num)),
         unit = norm_chr(unit_type_norm),
         period = norm_chr(s_period_norm)) %>%
  filter(is.finite(laeq), laeq >= 20, laeq <= 130) %>%
  mutate(row_vi = ifelse(is.finite(sd) & sd > 0 & is.finite(nm) & nm > 1, sd^2 / nm, NA_real_))

# ---- stage 1: report-level mean within unit ---------------------------------------
agg_study <- function(df, by) {
  df %>% group_by(across(all_of(by))) %>%
    summarise(
      n_rows = n(),
      n_var  = sum(!is.na(row_vi)),
      laeq_study = if (any(!is.na(row_vi))) {
        w <- 1 / row_vi[!is.na(row_vi)]; sum(w * laeq[!is.na(row_vi)]) / sum(w)
      } else mean(laeq, na.rm = TRUE),
      vi_study = if (any(!is.na(row_vi))) 1 / sum(1 / row_vi[!is.na(row_vi)]) else NA_real_,
      .groups = "drop")
}

# ---- stage 2: pool by unit (at least three reports with a variance) ------------------
pool_by <- function(su, min_k = 3) {
  su %>% filter(is.finite(vi_study), vi_study > 0) %>%
    group_by(unit) %>%
    group_modify(~ {
      if (nrow(.x) < min_k) return(tibble())
      bind_cols(dl_pool(.x$laeq_study, .x$vi_study),
                rma_mu = tryCatch(as.numeric(rma(yi = .x$laeq_study, vi = .x$vi_study,
                                  method = "DL")$b), error = function(e) NA_real_))
    }) %>% ungroup() %>% arrange(desc(k))
}

verified <- space_all %>% filter(laeq_db_flag == "exact")
write_out(pool_by(agg_study(verified, c("study_id", "unit"))), "02_space_pooled_by_unit")

printed_central <- space_all %>% filter(laeq_contrast_flag == "exact")
write_out(pool_by(agg_study(printed_central, c("study_id", "unit"))),
          "02_space_pooled_by_unit_printed_central")
