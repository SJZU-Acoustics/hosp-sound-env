# =============================================================================
# 21  Mean LAeq by functional unit from a mixed model of all verified LAeq
#     observations: laeq ~ 0 + unit + (1 | report), for units with at least
#     three reports. The two-stage pooled values of module 02 are set beside
#     the estimates.
# =============================================================================
source("code/helpers.R")
suppressMessages({library(lme4); library(metafor)})

sn <- read_csv(file.path(DATA_CLEAN,"space_noise.csv"), show_col_types=FALSE)
norm_chr <- function(x){x<-str_to_lower(str_trim(as.character(x)));ifelse(is.na(x)|x=="","unknown",x)}

d <- sn %>% mutate(laeq=suppressWarnings(as.numeric(laeq_db_mid)), unit=norm_chr(unit_type_norm)) %>%
  filter(laeq_db_flag=="exact", is.finite(laeq), laeq>=20, laeq<=130)

unit_ok <- d %>% group_by(unit) %>% summarise(ns=n_distinct(study_id), .groups="drop") %>%
  filter(ns>=3, unit!="unknown") %>% pull(unit)
dm <- d %>% filter(unit %in% unit_ok) %>% mutate(unit=factor(unit))

# random intercept for each report; one mean per unit
m <- lmer(laeq ~ 0 + unit + (1|study_id), data=dm, REML=TRUE,
          control=lmerControl(optimizer="bobyqa"))
fe <- summary(m)$coefficients
hier <- tibble(unit=str_remove(rownames(fe),"^unit"),
               hier_est=round(fe[,"Estimate"],4),
               hier_se=round(fe[,"Std. Error"],4),
               hier_ci_low=round(fe[,"Estimate"]-1.96*fe[,"Std. Error"],4),
               hier_ci_high=round(fe[,"Estimate"]+1.96*fe[,"Std. Error"],4))

dl <- read_csv(file.path(OUT_DIR,"02_space_pooled_by_unit.csv"), show_col_types=FALSE) %>%
  transmute(unit, dl_pooled=round(pooled,4), dl_k=k, dl_ci=sprintf("%.2f-%.2f",ci_low,ci_high))
cmp <- hier %>% left_join(dl, by="unit") %>%
  mutate(diff_vs_dl=ifelse(is.na(dl_pooled), NA_real_, round(hier_est-dl_pooled,2))) %>%
  arrange(desc(hier_est))
write_out(cmp,"21_hierarchical_vs_dl")
