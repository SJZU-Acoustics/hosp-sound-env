# =============================================================================
# 24  Tests of the pooled change in sound level by intervention category, with
#     Benjamini-Hochberg adjustment across the categories.
# =============================================================================
source("code/helpers.R")

bh_q <- function(p) p.adjust(p, method = "BH")

sub <- read_csv(file.path(OUT_DIR, "03_coarse_subgroup_by_type.csv"), show_col_types = FALSE)
A <- sub %>%
  mutate(se = (ci_high - ci_low) / (2 * 1.96),
         z  = pooled / se,
         p  = 2 * pnorm(-abs(z)),
         q  = bh_q(p)) %>%
  arrange(pooled) %>%
  select(intervention_type, k, pooled, ci_low, ci_high, i2, p, q)
write_out(A %>% mutate(across(where(is.numeric), ~round(.x, 4))),
          "24A_intervention_family_fdr")
