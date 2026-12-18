# =============================================================================
# helpers.R -- paths, pooling and effect-size functions shared by the analysis
# modules. Every module reads the data tables from intermediate/data/ (written
# by load_data.R) and writes its results as CSV files to intermediate/.
# =============================================================================
suppressMessages(library(tidyverse))

DATA_CLEAN <- "intermediate/data"
OUT_DIR    <- "intermediate"
dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)

pct <- function(x, d = 1) sprintf(paste0("%.", d, "f%%"), 100 * x)
write_out <- function(df, name) {
  readr::write_csv(df, file.path(OUT_DIR, paste0(name, ".csv")))
  invisible(df)
}

# ---- DerSimonian-Laird random-effects pool ------------------------------------
# Inputs: estimates yi and their variances vi. Returns the pooled estimate with
# its 95% confidence and prediction intervals, tau^2, I^2 and Q.
dl_pool <- function(yi, vi) {
  ok <- is.finite(yi) & is.finite(vi) & vi > 0
  yi <- yi[ok]; vi <- vi[ok]; k <- length(yi)
  if (k < 1) return(NULL)
  wi   <- 1 / vi
  muF  <- sum(wi * yi) / sum(wi)
  Q    <- sum(wi * (yi - muF)^2)
  Cc   <- sum(wi) - sum(wi^2) / sum(wi)
  tau2 <- if (Cc > 0) max(0, (Q - (k - 1)) / Cc) else 0
  wr   <- 1 / (vi + tau2)
  mu   <- sum(wr * yi) / sum(wr)
  se   <- sqrt(1 / sum(wr))
  pse  <- sqrt(tau2 + se^2)
  tcrit <- if (k >= 2) qt(0.975, k - 1) else 1.96
  i2   <- if (Q > 0) max(0, (Q - (k - 1)) / Q) * 100 else 0
  tibble(
    k = k, pooled = mu, ci_low = mu - 1.96 * se, ci_high = mu + 1.96 * se,
    pi_low = mu - tcrit * pse, pi_high = mu + tcrit * pse,
    tau2 = tau2, i2 = i2, Q = Q, p_Q = pchisq(Q, max(1, k - 1), lower.tail = FALSE)
  )
}

# ---- which printed levels count ---------------------------------------------------
# Absolute levels use laeq_db_flag: "exact" is a printed value that the report
# identifies as an A-weighted equivalent continuous level. A comparison of two
# values within one report uses laeq_contrast_flag, where any printed central
# level counts, because both sides carry the same metric.
contrast_flag <- function(df) df$laeq_contrast_flag

# ---- correlation equivalent of one result -----------------------------------------
# r is signed by the coded direction (sgn: 1, -1 or 0). A reported correlation
# keeps its size and takes the coded sign. Otherwise r comes from the two-sided
# p value and the sample size; a p value given as an upper bound is used at the
# bound, and p values below 0.0001 are set to 0.0001. A result reported only as
# not significant, or as no difference, enters as r = 0. A significant result
# whose direction is not coded, and a result without a test, are left out
# (r is NA) and named in status.
signed_r_equiv <- function(p, op, n, sgn, no_difference, corr = rep(NA_real_, length(p))) {
  df <- pmax(n - 2, 1); tt <- qt(1 - pmax(p, 1e-4) / 2, df); rp <- sqrt(tt^2 / (tt^2 + df))
  bound <- op %in% c(">", "≥")
  below_cutoff <- p < 0.05 | (p == 0.05 & op %in% c("<", "\u2264"))
  status <- dplyr::case_when(
    is.finite(corr) & sgn != 0                          ~ "reported_r",
    is.finite(p) & !bound & sgn != 0                    ~ "signed_from_p",
    is.finite(p) & !bound & sgn == 0 & below_cutoff     ~ "significant_direction_not_coded",
    is.finite(p) & !bound                               ~ "null",
    bound                                               ~ "null",
    no_difference                                       ~ "null",
    TRUE                                                ~ "no_test_reported")
  r <- dplyr::case_when(status == "reported_r" ~ sgn * abs(corr), status == "signed_from_p" ~ sgn * rp,
                        status == "null" ~ 0, TRUE ~ NA_real_)
  tibble::tibble(status = status, r_equiv = pmax(pmin(r, 0.99), -0.99))
}

# ---- associations between noise and outcomes, one population -----------------------
# Results that relate a difference in noise to a difference in an outcome, with
# at least five participants. Positive r: worse outcome with more noise.
coded_association_effects <- function(eff, who) {
  x <- eff %>% dplyr::filter(assoc_relation == "noise_outcome", population_norm == who) %>%
    dplyr::mutate(et = stringr::str_to_lower(tidyr::replace_na(effect_type, "")), v = suppressWarnings(as.numeric(effect_value)),
                  n = suppressWarnings(as.numeric(n_sample_num)), p = suppressWarnings(as.numeric(p_value)),
                  op = tidyr::replace_na(p_operator, ""), oc = stringr::str_to_lower(tidyr::replace_na(outcome_category_norm, "unknown")),
                  design = stringr::str_to_lower(tidyr::replace_na(study_design_norm, "")), design = ifelse(design == "", "unspecified", design),
                  sgn = dplyr::case_when(assoc_direction == "worse" ~ 1, assoc_direction == "better" ~ -1, TRUE ~ 0),
                  dir = dplyr::recode(assoc_direction, worse = "adverse", better = "beneficial", no_difference = "null", .default = "unclear"),
                  corr = ifelse(et %in% c("correlation", "pearson", "spearman", "r") & is.finite(v) & abs(v) < 1, v, NA_real_)) %>%
    dplyr::filter(is.finite(n), n >= 5)
  se <- signed_r_equiv(x$p, x$op, x$n, x$sgn, x$assoc_direction == "no_difference", x$corr)
  dplyr::bind_cols(x, se) %>% dplyr::rename(src = status)
}

# ---- intervention category of each report -------------------------------------------
# acoustic_treatment (built environment), behavioural_protocol (behaviour
# alone), device_ppe (personal devices), multicomponent_bundle (combined
# programmes) and unspecified; not_intervention marks reports whose phases are
# not a noise-reducing intervention.
intervention_families <- function() {
  readr::read_csv(file.path(DATA_CLEAN, "study_master.csv"), show_col_types = FALSE) %>%
    dplyr::filter(!is.na(intervention_family), intervention_family != "") %>%
    dplyr::transmute(study_id, family = intervention_family)
}

# REML across independent report means. The prediction interval retains the
# stated t(k - 1) convention for a further report.
unit_pool <- function(y, v) {
  fit <- metafor::rma.uni(yi = y, vi = v, method = "REML", control = list(maxiter = 1000))
  mu <- as.numeric(fit$b)
  spread <- qt(0.975, fit$k - 1) * sqrt(fit$tau2 + fit$se^2)
  tibble(k = fit$k, pooled = mu, ci_low = fit$ci.lb, ci_high = fit$ci.ub,
         pi_low = mu - spread, pi_high = mu + spread, tau2 = fit$tau2,
         i2 = fit$I2, Q = fit$QE, p_Q = fit$QEp, rma_mu = mu)
}
