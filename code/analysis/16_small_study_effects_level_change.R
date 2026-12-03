# =============================================================================
# 16  Small-study effects in the change in sound level after intervention:
#     Egger regression and trim-and-fill on the report-level changes.
# =============================================================================
source("code/helpers.R")
suppressMessages(library(metafor))

ce <- read_csv(file.path(OUT_DIR,"15A_intervention_effects_full.csv"), show_col_types=FALSE)
fit <- rma(yi=yi, vi=vi, data=ce, method="DL")
egg <- regtest(fit, model="lm")
tf  <- trimfill(fit)
pubbias <- tibble(metric=c("egger_z","egger_p","pooled","trimfill_adjusted","imputed_studies"),
                  value=round(c(egg$zval,egg$pval,fit$b,tf$b,tf$k0),3))
write_out(pubbias,"16_intervention_pubbias")
